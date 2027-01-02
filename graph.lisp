(in-package :graph-db)

;; Defined in unique-constraint.lisp (loaded after this file); declared so the
;; OPEN-GRAPH / CLOSE-GRAPH hooks below compile without forward-reference warnings.
(declaim (ftype (function (t) t)
                rebuild-unique-indexes save-unique-index-roots restore-unique-index-roots
                install-unique-tuple-constraints install-unique-slot-constraints
                rebuild-secondary-indexes save-secondary-index-roots
                restore-secondary-index-roots install-secondary-indexes
                ;; spatial-query.lisp / spatial-registry.lisp (both load later)
                rebuild-spatial-indexes report-degraded-spatial-indexes
                %graph-may-hold-geometry-p
                ;; count-journal.lisp (GH #521)
                close-count-journal
                install-spatial-indexes))
;; count-journal.lisp (GH #521).
(declaim (ftype (function (t t) t) finish-count-recovery)
         (ftype (function (t t &key (:untrusted t)) t)
                prepare-count-recovery))
;; transactions.lisp and tx-overlay.lisp load later too; VECTOR-SEARCH's
;; overlay half (GH #410) calls these.
(declaim (ftype function current-overlay overlay-effective-write
                overlay-live-nodes node-vector-index-slots %segment-key
                %node-segment-value))

;;; ---------------------------------------------------------------------------
;;; Spatial index persistence -- the v3 sidecar.
;;;
;;; One index per (declaring-class . geometry-slot) (spatial-registry.lisp), each
;;; a heap-backed ordered map in the graph's INDEXES memory.  Their root addresses
;;; are persisted to spatial-indexes.dat, exactly as views, :unique and the general
;;; ordered indexes persist theirs, so OPEN-GRAPH REOPENS them by address instead
;;; of allocating fresh ones.
;;;
;;; This is not merely a speed-up.  GC-HEAP sweeps heap.dat only; nothing ever
;;; reclaims indexes.dat.  An open that allocated fresh ordered maps ORPHANED the
;;; previous run's with no root address left to free them by, so the indexes region
;;; grew without bound -- a megabyte per open on a few hundred polygons -- until it
;;; was exhausted.  Reopening by address is what closes that.
;;; ---------------------------------------------------------------------------

(defvar *sidecar-write-lock* (make-recursive-lock "sidecar write")
  "Held for one sidecar's write: a root file is written from the commit
path and from a build on another thread (GH #520), and both would use
the one .tmp name.")

(defun %atomic-cl-store (object path)
  "CL-STORE OBJECT to PATH torn-write-safe (GH #63): write to PATH.tmp in the
same directory, then rename(2) (%RENAME-FILE) into place.  A crash mid-write
leaves only the .tmp file behind; PATH itself is always either the previous
complete sidecar or the new one, never a partial write.  Shared by the
index sidecar writers, SAVE-SCHEMA and SAVE-VIEWS (GH #10036)."
  (when *tripwire-roots* (%tripwire-check path))
  (let ((tmp (format nil "~A.tmp" (namestring path))))
    (with-recursive-lock-held (*sidecar-write-lock*)
      (cl-store:store object tmp)
      (%rename-file tmp path))))

(defun %drop-retired-roots (file records retired-p)
  "Rewrite the root sidecar FILE without those of RECORDS that RETIRED-P
is true of; returns them.  Call it before their pages are freed: a file
that still names a freed address has it freed again, under whatever
holds the blocks by then, at the open after an unclean close (GH #520)."
  (let ((retired (remove-if-not retired-p records)))
    (when retired
      (%atomic-cl-store (remove-if retired-p records) file))
    retired))

(defun spatial-indexes-root-file (location)
  (format nil "~A/spatial-indexes.dat" location))

(defun spatial-index-root-file (location)
  "The PRE-v3 single-index sidecar.  Its presence with no spatial-indexes.dat is
the migration signal; it is never written any more, and is left in place rather
than renamed -- the old RESTORE-SPATIAL-INDEX treats a missing file as an EMPTY
index rather than a rebuild, so renaming would make a downgrade fail silently.
Downgrade after migration is unsupported either way."
  (format nil "~A/spatial-index.root" location))

(defun save-spatial-index-roots (graph &key (complete t) settled)
  "Persist every spatial index's root, precision, backend, insert cap and precision
histogram, plus a COMPLETE marker.  Called at CLOSE-GRAPH, by OPEN-GRAPH and by the
rebuild/regenerate admin ops -- NOT on the commit path.  It deliberately never runs while a
transaction holds the manager lock: it once fired on an index creation and on a
coarsest-precision decrease, but that put CL-STORE file I/O on the post-durability
commit path under that lock (a convoy point and a failure-injection point after the
data is already durable).  Crash-correctness of the histogram now comes from
OPEN-GRAPH re-deriving the spatial indexes from the recovered nodes after WAL
replay, not from an incremental write here.

:COMPLETE distinguishes a sidecar that names every index the registry is supposed
to hold from one written partway through a multi-index operation
(REBUILD-SPATIAL-INDEXES, REGENERATE-SPATIAL-INDEX): those bracket their own work
with an immediate :COMPLETE NIL save and a closing :COMPLETE T save once every
index is back in place, so a crash in between leaves a sidecar that is perfectly
readable and internally well-formed, but RESTORE-SPATIAL-INDEX-ROOTS must still
refuse to trust it -- the alternative is a reopen that silently treats an index the
crash never got to recreate as legitimately empty, forever.

SETTLED is true only from CLOSE-GRAPH.  A sidecar without it was written while the
store was open, and a commit may have added an index or a coarser cell since: the
next open re-derives the indexes (GH #10030).

No-op on a graph with no INDEXES heap -- a memory-graph, whose indexes are in-RAM
mem-skip-lists with no heap address to persist.  Its spatial registry rides the
checkpoint image instead."
  (when (and (indexes graph) (spatial-indexes graph))
    (let ((roots '()))
      (maphash (lambda (key idx)
                 ;; Only a heap-backed ordered map has an address; skip anything
                 ;; else rather than signalling, so a hybrid graph still closes.
                 (when (view-index-p (spatial-index-skip-list idx))
                   (push (list (car key) (cdr key)
                               (spatial-index-address idx)
                               (spatial-index-precision idx)
                               (spatial-index-backend idx)
                               (spatial-index-max-cells idx)
                               (copy-seq (spatial-index-precision-counts idx)))
                         roots)))
               (spatial-indexes graph))
      (%atomic-cl-store (list :format +spatial-index-format+
                              :complete complete
                              :settled settled
                              :indexes roots)
                        (spatial-indexes-root-file (location graph)))))
  nil)

(defun restore-spatial-index-roots (graph)
  "Reopen the spatial indexes from the v5 sidecar -- no node scan.  Returns T
when one was present, current, and COMPLETE; NIL to fall back to REBUILD-
SPATIAL-INDEXES (a fresh graph, a pre-v5 graph, a crash before any root was
written, a sidecar too damaged to read, or one a crashed rebuild left marked
:COMPLETE NIL).  No-op returning NIL on a graph with no INDEXES heap.

An UNREADABLE sidecar falls back rather than propagating.  Unlike the unique and
secondary sidecars -- written only at CLOSE-GRAPH -- this one is also written at
index creation and on a coarsening, i.e. from inside a commit, so a crash CAN tear
it; and the nodes remain authoritative, so a rebuild always reconstructs the truth.
Refusing to open a graph whose node data is entirely intact would be the wrong
trade.  Only the read is guarded: a well-formed sidecar whose RECORDS are
malformed still signals, because that is a code defect, not a torn write.

A well-formed but INCOMPLETE sidecar is the second, independent reason to fall
back: readable and internally consistent, but naming fewer indexes than the
registry is supposed to hold because the rebuild that wrote it never reached its
closing save (see SAVE-SPATIAL-INDEX-ROOTS).  A sidecar with no :COMPLETE key at
all -- the shape written before this marker existed -- reads as complete via the
DESTRUCTURING-BIND default below, not as a special case, so a graph already on the
current format is never forced into a needless rebuild by this change.

A COMPLETE v3 or v4 sidecar is stale but still ADOPTED before the fall-back --
see the comment at the OPEN below.

The second value is true when the sidecar is not SETTLED: no clean close wrote it,
or an engine before GH #10030 did.  Its roots are open, but the caller must
re-derive the indexes before a query reads one."
  (let ((file (and (indexes graph) (spatial-indexes-root-file (location graph)))))
    (when (and file (probe-file file))
      (destructuring-bind (&key format indexes (complete t) settled
                           &allow-other-keys)
          (handler-case (cl-store:restore file)
            (error (e)
              (warn "Spatial index sidecar ~A is unreadable (~A); re-deriving the ~
                     indexes from live node geometries, which are authoritative."
                    file e)
              nil))
        ;; A COMPLETE v3, v4 or v5 sidecar has v6's layout and names LIVE
        ;; ordered maps; only their CONTENT is stale (v3's multipolygon cells,
        ;; GH #103; v4's untagged entries, GH #104; v5's one index per class,
        ;; #60).  Open those roots too -- not to
        ;; trust them, but so REBUILD-SPATIAL-INDEXES can FREE them: the
        ;; registry is the only place it looks for storage to reclaim, so
        ;; skipping this strands every stale index in a region GC-HEAP never
        ;; sweeps.  Returning NIL is what routes to that rebuild.
        (when (and complete
                   (member format (list +spatial-index-format+ 3 4 5)))
          ;; A tree a killed process was writing is not opened (GH
          ;; #528): NIL routes to REBUILD-SPATIAL-INDEXES, which frees
          ;; the indexes reopened so far and re-derives every one.
          (handler-case
              (progn
                (dolist (r indexes)
                  (destructuring-bind (owner slot address precision backend
                                       max-cells &optional counts)
                      r
                    (setf (gethash (cons owner slot)
                                   (spatial-indexes graph))
                          (open-spatial-index
                           (indexes graph) address
                           :precision precision :backend backend
                           :max-cells max-cells
                           :precision-counts counts))))
                (values (eql format +spatial-index-format+) (not settled)))
            (bplus-tree-interrupted-write (c)
              (warn "A spatial index was being written when its ~
process died (~A); re-deriving the spatial indexes from the nodes." c)
              nil)))))))

(defun all-node-classes-with-vector-index-slots (graph)
  "The node classes of GRAPH that declare at least one :VECTOR-INDEX slot.  Note
this can list several classes (a whole hierarchy) for the SAME segment -- a
:VECTOR-INDEX slot's effective-slot inheritance means both the declaring class
and its subclasses report it (node-class.lisp).  Callers that open/rebuild
segments must dedup by owner (see ALL-VECTOR-SEGMENT-OWNER-KEYS) so one shared
owner segment is not opened/rebuilt once per subclass."
  (loop for nt in (all-node-types graph)
        for name = (if (node-type-p nt) (node-type-name nt) nt)
        for class = (and name (find-class name nil))
        when (and class (class-finalized-p class)
                  (node-vector-index-slots class))
          collect class))

(defun all-vector-segment-owner-keys (graph)
  "The distinct (OWNER-NAME . SLOT-NAME) segment keys across GRAPH's
:VECTOR-INDEX slots.  Several classes in a hierarchy report the same slot
(effective-slot inheritance -- see ALL-NODE-CLASSES-WITH-VECTOR-INDEX-SLOTS),
but under Model B they share ONE owner segment (%VECTOR-INDEX-SLOT-OWNER-NAME),
so each (owner, slot) pair is returned exactly once regardless of how many
concrete classes declare it -- the open/rebuild path must open or rebuild the
owner segment ONCE, not once per subclass."
  (let ((seen (make-hash-table :test 'equal))
        (keys '()))
    (dolist (class (all-node-classes-with-vector-index-slots graph))
      (dolist (slot (node-vector-index-slots class))
        (let ((key (cons (%vector-index-slot-owner-name class slot) slot)))
          (unless (gethash key seen)
            (setf (gethash key seen) t)
            (push key keys)))))
    (nreverse keys)))

(defun %vector-segment-owner-has-nodes-p (graph owner-name)
  "True when OWNER-NAME's vertex type index holds at least one live entry,
subclasses included -- i.e. when REBUILD-VECTOR-SEGMENT's MAP-VERTICES sweep of
OWNER-NAME could visit anything at all.

Reads the TYPE INDEX only and stops at the first id: it never calls
LOOKUP-VERTEX, so it does not deserialize a single node, where the sweep it
guards deserializes every one of them.  (Same non-local exit out of
MAP-INDEX-LIST that INDEX-LIST-MEMBER-P uses.)

Deliberately conservative: an index list holding only DELETED nodes still
answers T (the memory backend keeps deleted ids indexed by design), so this can
only ever permit a sweep that finds nothing -- never suppress one that would
have found something."
  (dolist (type-id (resolve-node-type-ids owner-name :vertex :graph graph) nil)
    (let ((il (get-type-index-list (vertex-index graph) type-id)))
      (when il
        (map-index-list (lambda (id)
                          (declare (ignore id))
                          (return-from %vector-segment-owner-has-nodes-p t))
                        il)))))

(defun restore-vector-segments (graph)
  "For every distinct (OWNER, SLOT) :VECTOR-INDEX segment, open the existing
segment as-is if it was cleanly closed, else rebuild it from nodes (a rebuild
sweeps in every subclass instance too -- see REBUILD-VECTOR-SEGMENT).  Runs at
open, before the graph accepts writes (quiescent).  Keyed by owner, not by
concrete class, so a shared owner segment is opened/rebuilt exactly once even
when several subclasses declare the same :VECTOR-INDEX slot.

A MISSING segment file is REBUILT, not skipped.  The vertices are present and
authoritative and the segment is derived from them, so an absent file is exactly
the case REBUILD-VECTOR-SEGMENT exists for.  Skipping it -- the old behaviour --
opened the graph clean with a permanently empty vector index, no warning and no
error, so VECTOR-SEARCH returned nothing for a corpus that was entirely intact
in the vertices; it also made \"delete the segment file and let it rebuild\", the
intuitive operator recovery, a silent no-op.  Recovering vectors from a file
that should have existed does warn: the file did not go missing by itself.

But an absent file is ALSO the normal state of a slot that has never been
written -- segments are created lazily on the first conforming write -- and
there the rebuild would sweep the whole corpus, find nothing, create nothing,
and so leave no file for the NEXT open to find either: the same fruitless sweep
on every open thereafter, forever.  Nothing about that state is an error, so it
must not cost anything.  The sweep is therefore gated on
%VECTOR-SEGMENT-OWNER-HAS-NODES-P: an owner class with no nodes in the type
index is skipped outright, in O(1) and without deserializing a node.

That gate bounds the empty-owner case exactly; it does NOT bound the other
never-written shape, an owner class that is FULL of nodes none of which has a
vector yet -- the migration window REBUILD-VECTOR-SEGMENT-BATCHED exists for.
That case still pays one counting sweep per open (no segment is created, so no
puts and no second pass), and it self-terminates the moment any vector is
written, because that write creates the file.  Bounding it too would take a
persisted \"nothing to index here\" marker, which is a new on-disk artifact
whose staleness would reintroduce exactly the silent-empty-index bug above;
deliberately not done here."
  (dolist (key (all-vector-segment-owner-keys graph))
    (destructuring-bind (owner-name . slot) key
      (let ((path (%segment-file graph owner-name slot)))
        (cond
          ((probe-file path)
           (let ((seg (open-vector-segment path)))
             (if (segment-clean-shutdown-p seg)
                 (setf (gethash (cons owner-name slot) (vector-segments graph)) seg)
                 (progn
                   (close-vector-segment seg)
                   ;; Warn BEFORE, not after: on a large corpus this rebuild is
                   ;; the reason the open appears to hang, and an operator who
                   ;; only learns about it once it finishes has been told
                   ;; nothing useful.  The missing-file branch below warns after
                   ;; instead, because there the recovered count IS the
                   ;; diagnostic and a graph that legitimately has no vectors
                   ;; must stay silent.
                   (warn "vector segment ~A was not closed cleanly; rebuilding it ~
                          from the vertices, which are authoritative.  This scans ~
                          every ~A node and can take a while on a large corpus."
                         path owner-name)
                   (rebuild-vector-segment-as-it-was graph owner-name
                                                     slot seg)))))
          ((%vector-segment-owner-has-nodes-p graph owner-name)
           (let ((seg (rebuild-vector-segment-as-it-was graph owner-name
                                                        slot nil)))
             (when seg
               (warn "vector segment file ~A was missing at open; rebuilt ~D ~
                      entries from the vertices, which are authoritative."
                     path (segment-live-count seg)))))
          ;; No file and no nodes of the owner type: nothing to index, nothing
          ;; to warn about, and nothing to scan.
          (t nil))))))

(defun %class-declares-vector-index-p (class slot-name)
  "True when CLASS or an ancestor declares SLOT-NAME :vector-index t --
the discrimination behind VECTOR-SEARCH's second value (GH #293)."
  (some (lambda (c)
          (find-if (lambda (sd)
                     (and (eq (slot-definition-name sd) slot-name)
                          (ignore-errors (vector-index-p sd))))
                   (class-direct-slots c)))
        (class-precedence-list class)))

(defun %overlay-vector-hits (ov key slot-name query-vector filter)
  "(SCORE . ID) for the open transaction's own live nodes whose SLOT-NAME
vector the apply pass will store in the segment KEY names, scored against
QUERY-VECTOR; FILTER as VECTOR-SEARCH's.  A vector of another length is
left out: the commit would refuse it (GH #410)."
  (loop for n in (overlay-live-nodes ov)
        for v = (and (member slot-name
                             (node-vector-index-slots (class-of n)))
                     (equal (%segment-key n slot-name) key)
                     (%node-segment-value n slot-name))
        when (and v
                  (= (length v) (length query-vector))
                  (or (null filter) (funcall filter (id n))))
          collect (cons (%cosine query-vector v) (id n))))

(defun %top-k-hits (hits k)
  "HITS, (SCORE . ID) conses, in the segment's ranking order, cut to K."
  (let ((sorted (sort (copy-list hits)
                      (lambda (a b)
                        (%score-before-p (car a) (cdr a) (car b) (cdr b))))))
    (subseq sorted 0 (min k (length sorted)))))

(defun vector-search (graph class-name slot-name query-vector k
                      &key filter)
  "Top-K nodes of CLASS-NAME (and its subclasses) whose SLOT-NAME vector is
nearest QUERY-VECTOR by cosine, as (score . node-id) conses, best first.

Resolves the OWNER segment for (CLASS-NAME, SLOT-NAME) -- under Model B one
segment per declaring class holds the whole hierarchy -- and scans it.  Returns
NIL when no segment exists yet: segments are created lazily on the first
conforming write, so a declared-but-never-written slot simply has nothing to
search.

The SECOND value disambiguates an empty first value (GH #293):
:OK (a real, possibly empty, answer), :NO-SUCH-CLASS, :NOT-A-VECTOR-
INDEX-SLOT (the typo case that used to be indistinguishable from an
empty index), or :NO-SEGMENT-YET (declared, never written -- the
legitimate lazy case).

:FILTER (GH #293) is a function of the candidate's node id, applied
INSIDE the scan before the vector is read, so a bounded query fills K
with in-bounds hits instead of post-filtering below K.  The filter never
sees a node -- the segment's no-materialisation property survives.

Inside an open transaction the answer is what it will commit (GH #410):
the scan skips an id the transaction wrote, its own live nodes' current
vectors are scored (%OVERLAY-VECTOR-HITS) and the K best of both are
returned; with no segment yet, own hits alone answer :OK."
  (let* ((class (find-class class-name nil))
         (owner (and class (%vector-index-slot-owner-name class slot-name)))
         (key (cons owner slot-name))
         (segment (and owner (gethash key (vector-segments graph)))))
    (cond ((null class) (values nil :no-such-class))
          ((not (%class-declares-vector-index-p class slot-name))
           (values nil :not-a-vector-index-slot))
          (t
           (let* ((ov (current-overlay graph))
                  (own (and ov (%overlay-vector-hits ov key slot-name
                                                     query-vector filter)))
                  (skip (and ov
                             (lambda (id)
                               (and (not (overlay-effective-write ov id))
                                    (or (null filter)
                                        (funcall filter id)))))))
             (cond ((and (null segment) (null own))
                    (values nil :no-segment-yet))
                   ((null segment) (values (%top-k-hits own k) :ok))
                   (t
                    (let ((hits (%scan-live-segment graph key segment
                                                    query-vector k
                                                    (or skip filter))))
                      (values (if own (%top-k-hits (append hits own) k) hits)
                              :ok)))))))))

(defun %scan-live-segment (graph key segment query-vector k filter)
  "SEGMENT-SCAN, re-fetching the segment once from GRAPH's table when the
one in hand was closed under us by a rebuild or reset (GH #54).  The
replacement is registered before the old one is closed, so one re-fetch
finds it; a second SEGMENT-CLOSED propagates."
  (handler-case (segment-scan segment query-vector k :filter filter)
    (segment-closed ()
      (let ((live (gethash key (vector-segments graph))))
        (if (and live (not (eq live segment)))
            (segment-scan live query-vector k :filter filter)
            nil)))))

(defstruct (%graph-open-state (:conc-name %gos-))
  "Mutable state MAKE-GRAPH/OPEN-GRAPH thread through their private
%MAKE-GRAPH-1/%OPEN-GRAPH-1 body so an abort mid-open can find what to
tear down (GH #224).  RAW is every fd-bearing resource opened before
GRAPH itself existed; GRAPH is the constructed instance once
MAKE-INSTANCE succeeds (RAW is cleared then -- GRAPH's own slots take
over).  MUTATED is set just before the first step that can write real
data against an EXISTING store's heap (recovery/rebuild on OPEN-GRAPH,
WAL replay on MAKE-GRAPH) -- see %ABORT-GRAPH-OPEN, GH #224 review C1.
INHERITED-MARKER is set when a recovering open found a .dirty marker
already there (GH #518): an abort must leave that one.  MARKER is the
location whose marker this open or make wrote where none was, before
its first write (GH #10118)."
  raw graph mutated inherited-marker marker
  ;; (ID RECORDS) once this open restored the store from its checkpoint
  ;; ID and replayed RECORDS of its log above it (GH #10120).
  restored)

(defun %close-open-resource (r)
  "Best-effort close of one fd-bearing resource R of unknown runtime
type (GH #224) -- the exact set MAKE-GRAPH/OPEN-GRAPH ever hand to a
fresh GRAPH's slots.  Catches SERIOUS-CONDITION, not just ERROR (the
CLOSE-GRAPH snapshot precedent, GH #119/#120): a STORAGE-CONDITION mid-
teardown must not replace the caller's original condition either.
Never signals; NIL is silently a no-op."
  (handler-case
      (cond ((type-index-p r) (close-type-index r))
            ((vev-index-p r) (close-vev-index r))
            ((ve-index-p r) (close-ve-index r))
            ((lhash-p r) (close-lhash r))
            ((memory-p r) (close-memory r)))
    (serious-condition () nil)))

(defun %abort-graph-open (state)
  "Best-effort teardown for a GRAPH construction aborted partway
through MAKE-GRAPH/OPEN-GRAPH (GH #224), using STATE
(%GRAPH-OPEN-STATE) as %MAKE-GRAPH-1/%OPEN-GRAPH-1 left it.
%GOS-RAW is every fd-bearing resource opened before GRAPH itself
existed -- MAKE-INSTANCE evaluates its initarg value-forms before it
runs, so an error partway through that argument list (the original bug
report's case) leaves each already-opened one reachable from nothing
but a local variable, unless the caller pushed it onto %GOS-RAW as it
went.  %GOS-GRAPH is the constructed instance, or NIL if MAKE-INSTANCE
itself never returned; once it exists it owns everything in %GOS-RAW
via its own slots and the caller clears %GOS-RAW right then, so the
two branches below never name the same object twice.

Also: stops replication FIRST (mirrors CLOSE-GRAPH's own ordering) --
a master's accept-loop thread and listening socket must not survive
referencing a graph whose mmaps this function is about to close, or a
retried open on the same port fails EADDRINUSE (GH #224 review I2b);
closes every open vector segment, the same fd-bearing-and-dirty-flagged
resource CLOSE-GRAPH's own MAPHASH over VECTOR-SEGMENTS closes (GH #224
review I2) -- RESTORE-VECTOR-SEGMENTS opens one mmap per (owner . slot)
and marks each dirty on open, so a failure anywhere after it (the
STORE-ID-COLLISION-ERROR case #224 was filed for included) leaked
these and forced a rebuild on the next open; deregisters GRAPH from
*GRAPHS*/the open-store vector if that ran before the failure.

Finally, removes a .dirty marker this open wrote -- but ONLY when
%GOS-MUTATED is NIL.  OPEN-GRAPH's recovery/rebuild steps
(GC-HEAP, RECOVER-TRANSACTIONS, REBUILD-SPATIAL/UNIQUE-INDEXES,
INSTALL-SECONDARY-INDEXES) and MAKE-GRAPH's WAL replay run AFTER the
.dirty write and BEFORE CLOSE-GRAPH would ever get to save fresh index
roots; deleting the sentinel here would let a subsequent OPEN-GRAPH
adopt the OLD roots against this now-mutated heap with no recovery
pass to catch the mismatch (CLOSE-GRAPH's own comment on
SAVE-UNIQUE-INDEX-ROOTS/SAVE-SECONDARY-INDEX-ROOTS names this exact
hazard).  Leaving .dirty in place when MUTATED is T is correct: the
store now genuinely requires recovery.  When nothing mutating ran,
whatever is durable is exactly what a fresh MAKE-GRAPH/an unmodified
reopen wrote, and .dirty existing at all here means (by each function's
own upfront invariant) THIS open is the one that wrote it, so deleting
it is safe (GH #224 review C1).  The one exception is a recovering
open (GH #518), which found the marker there: %GOS-INHERITED-MARKER
keeps it.

Never signals -- the caller's UNWIND-PROTECT re-raises the original
condition unchanged."
  (let ((raw (%gos-raw state))
        (graph (%gos-graph state))
        (mutated (or (%gos-mutated state)
                     (%gos-inherited-marker state))))
    (dolist (r raw) (%close-open-resource r))
    (when graph
      (ignore-errors (stop-replication graph))
      (ignore-errors
        (maphash (lambda (k seg)
                   (declare (ignore k))
                   (ignore-errors (close-vector-segment seg)))
                 (vector-segments graph)))
      ;; The count journal is a mapping and an fd too (GH #521).
      (ignore-errors (close-count-journal graph))
      (ignore-errors
        (when (eq graph (gethash (graph-name graph) *graphs*))
          (remhash (graph-name graph) *graphs*)))
      (ignore-errors (%unregister-open-store graph))
      (ignore-errors (%close-open-resource (vertex-index graph)))
      (ignore-errors (%close-open-resource (edge-index graph)))
      (ignore-errors (%close-open-resource (vev-index graph)))
      (ignore-errors (%close-open-resource (ve-index-in graph)))
      (ignore-errors (%close-open-resource (ve-index-out graph)))
      (ignore-errors (%close-open-resource (vertex-table graph)))
      (ignore-errors (%close-open-resource (edge-table graph)))
      (ignore-errors (%close-open-resource (indexes graph)))
      (ignore-errors (%close-open-resource (heap graph)))
      (ignore-errors (close-replication-log graph))
      (ignore-errors (close-store-log graph))
      (ignore-errors
        (when (and (slot-exists-p graph 'applied-op-ids)
                   (slot-boundp graph 'applied-op-ids)
                   (lhash-p (applied-op-ids graph)))
          (close-lhash (applied-op-ids graph))))
      (ignore-errors (close-peer-logs graph)))
    ;; With or without a graph: the marker is written first (GH #10118).
    ;; A flush that fails leaves it.
    (when (and (%gos-marker state) (not mutated))
      (ignore-errors (%take-marker-away (%gos-marker state)))))
  nil)

(defun %make-graph-1
    (name location state &key master-p slave-p master-host
                              replication-port replication-key package
                              replay-txn-dir buffer-pool-p buffer-pool-size
                              vertex-buckets edge-buckets heap-size
                              index-size keep-revisions spatial-precision
                              spatial-max-cells replication-filter
                              peer-role origin-id peer-host export-predicate
                              device-registry merge-policy reference-classes
                              peer-schema-version index-backend
                              spatial-index-backend system-clock
                              recovery-policy durability log-keep-size)
  ;; Private body of MAKE-GRAPH (GH #224): everything that opens an fd
  ;; or registers the graph lives here, wrapped by MAKE-GRAPH's
  ;; UNWIND-PROTECT.  STATE is a (RAW . GRAPH) cons this function
  ;; updates as it goes, so an abort mid-way still knows what to tear
  ;; down -- see %ABORT-GRAPH-OPEN.
  (ensure-directories-exist location)
  (let* ((path (pathname location)))
    (unless (probe-file path)
      (error "Unable to open graph location ~A" path))
    ;; The marker first, and on the disk: without one a store has to
    ;; be whole (GH #10118; the checkpoint design, section 6).
    (setf (%gos-marker state) location)
    (%write-marker location)
    ;; GH #170 Task 4: persisted once, at create, before anything else
    ;; touches LOCATION -- SET-STORE-RECOVERY-POLICY validates the value.
    (when recovery-policy
      (set-store-recovery-policy path recovery-policy))
    (when buffer-pool-p
      (ensure-buffer-pool buffer-pool-size))
    (let (heap vertex-table edge-table indexes ve-index-in ve-index-out
          vev-index graph)
      ;; GH #224: MAKE-INSTANCE evaluates its initarg value-forms before
      ;; it runs, so an error partway through that argument list -- the
      ;; original bug report's steady-state case -- would otherwise
      ;; leave every already-opened resource here unreachable from any
      ;; variable.  Push each one onto STATE's raw list as soon as it
      ;; is bound, so %ABORT-GRAPH-OPEN can still find and close it.
      (setq heap (create-memory (format nil "~A/heap.dat" path)
                                heap-size))
      (push heap (%gos-raw state))
      (setq vertex-table (make-vertex-table
                          (format nil "~A/vertex/" path)
                          :base-buckets vertex-buckets))
      (push vertex-table (%gos-raw state))
      (setq edge-table (make-edge-table
                        (format nil "~A/edge/" path)
                        :base-buckets edge-buckets))
      (push edge-table (%gos-raw state))
      (setq indexes (create-memory
                     (format nil "~A/indexes.dat" path)
                     index-size))
      (push indexes (%gos-raw state))
      (setq ve-index-in (make-ve-index
                         (format nil "~A/ve-index-in/" path)))
      (push ve-index-in (%gos-raw state))
      (setq ve-index-out (make-ve-index
                          (format nil "~A/ve-index-out/" path)))
      (push ve-index-out (%gos-raw state))
      (setq vev-index (make-vev-index (format nil "~A/vev-index/" path)))
      (push vev-index (%gos-raw state))
      (setq graph
            (make-instance
             (cond (slave-p 'slave-graph)
                   (master-p 'master-graph)
                   (peer-role 'peer-graph)
                   (t 'graph))
             :graph-name name
             :location path
             :index-backend index-backend
             :spatial-index-backend spatial-index-backend
             :views
             #+sbcl (make-hash-table :synchronized t)
             #+ccl (make-hash-table :shared t)
             #+lispworks (make-hash-table :single-thread nil)
             #+ecl (make-hash-table #+graph-db-ecl-sync-hash :synchronized
                                     #+graph-db-ecl-sync-hash t)
             :cache
             (make-id-table :synchronized t :weakness :value)
             :replication-key replication-key
             :replication-port replication-port
             :vertex-table vertex-table
             :edge-table edge-table
             :heap heap
             :indexes indexes
             :ve-index-in ve-index-in
             :ve-index-out ve-index-out
             :vev-index vev-index))
      ;; GRAPH now owns every resource above via its own slots -- hand
      ;; cleanup off to the GRAPH-based path in %ABORT-GRAPH-OPEN.  Set
      ;; %GOS-GRAPH BEFORE clearing %GOS-RAW (GH #224 review M2): if an
      ;; async interrupt lands between the two SETFs, RAW staying non-
      ;; NIL a moment longer only costs a redundant (IGNORE-ERRORS-
      ;; wrapped) close, where the other order would drop every
      ;; resource from STATE entirely.
      (setf (%gos-graph state) graph (%gos-raw state) nil)
      (setf (vertex-index graph)
            (make-type-index
             (format nil "~A/vertex-index.dat" path) heap))
      (setf (edge-index graph)
            (make-type-index
             (format nil "~A/edge-index.dat" path) heap))
      ;; (MVCC: the lhash value-finalizer that copied node bytes under the bucket
      ;; lock is gone; read paths now materialize bytes under a read pin instead.)
      (let ((*graph* graph))
        (init-schema graph)
        ;; MVCC: graph-wide default retained-version count (per-type overrides via
        ;; def-vertex/def-edge :keep-revisions).  Set before update-schema persists.
        (setf (schema-keep-revisions (schema graph)) keep-revisions)
        (update-schema graph)
        (setf (graph-default-spatial-precision graph) (or spatial-precision 7))
        (setf (graph-default-spatial-max-cells graph) (or spatial-max-cells +spatial-insert-max-cells+))
        ;; REBUILD-SPATIAL-INDEXES persists the (empty, on a fresh graph) sidecar
        ;; itself once it finishes; a trailing save here would just be a redundant
        ;; duplicate of the exact same state.
        (rebuild-spatial-indexes graph)
        (setf (gethash name *graphs*) graph)
        (%register-open-store graph))
      (when slave-p
        (setf (master-host graph) master-host)
        ;; Set the subset filter before replay/replication so the slave applies
        ;; only its subset from the very first transaction.
        (when replication-filter
          (setf (replication-filter graph) replication-filter))
        (when replay-txn-dir
          ;; GH #224 review C1: REPLAY writes real transaction data
          ;; into this fresh graph's heap; %ABORT-GRAPH-OPEN must not
          ;; delete .dirty past this point (see %OPEN-GRAPH-1's mirror
          ;; of this flag for the reopen case).
          (setf (%gos-mutated state) t)
          (let ((*graph* graph))
            (replay graph replay-txn-dir package))))
      (when peer-role
        (setf (peer-role graph) peer-role
              (origin-id graph) origin-id
              (peer-host graph) peer-host
              (export-predicate graph) export-predicate
              (merge-policy graph) merge-policy
              (device-registry graph) device-registry
              (reference-classes graph) reference-classes
              (peer-schema-version graph) peer-schema-version
              ;; B1/PT-8: reload the durable Lamport clock so it never resets on
              ;; restart (0 for a fresh graph, the persisted value on reopen).
              (lamport-counter graph) (load-lamport-counter graph)
              ;; B2b: recover per-field Lamport stamps (v1 in-memory snapshot).
              (field-stamps graph) (load-field-stamps graph)
              ;; #6: recover the :ORIGIN-scope per-node origin partitions.
              (node-origins graph) (load-node-origins graph)
              ;; B3: recover the durable conflict records for the review surface.
              (peer-conflicts graph) (load-peer-conflicts graph)
              ;; GH #151: refused pushes, durable on both roles.
              (peer-rejections graph) (load-peer-rejections graph)
              ;; WP-3: durable applied-op-id dedup index -- op-id (16-byte uuid key)
              ;; -> lamport (uint64 value), the make-lhash defaults.
              (applied-op-ids graph)
              (make-lhash :location (format nil "~A/applied-ops/" path)
                          :buckets 8)))
      ;; Unlike OPEN-GRAPH, this TM does not need :OPENING (review round
      ;; 3): MAKE-GRAPH's *GRAPHS* registration above already runs before
      ;; this construction, same as before I4, and there is no RECOVER-
      ;; TRANSACTIONS/rebuild step here for a racing writer to collide
      ;; with -- a write against the still-unbound TRANSACTION-MANAGER
      ;; slot in that window signals a loud unbound-slot error, the same
      ;; acceptable pre-#170 behaviour (GH #170).
      (setf (transaction-manager graph)
            (make-instance 'transaction-manager
                           :graph graph)
            (graph-durability graph) durability)
      (note-log-keep-size graph log-keep-size)
      (when system-clock
        (attach-to-system-clock graph system-clock))
      (ensure-directories-exist (persistent-transaction-directory graph))
      (init-replication-log graph)
      (open-store-log graph)
      ;; Build the DEF-UNIQUE constraints registered for this graph, as
      ;; OPEN-GRAPH does.  A fresh graph has no nodes, so this registers empty
      ;; indexes rather than scanning -- but registration is what lets an
      ;; ABSENT index mean "not built yet" instead of "brand new", which the
      ;; consult-only commit path now relies on (GH #129).  After the slave
      ;; replay above, so a subset replay is covered.
      (let ((*graph* graph))
        (install-unique-tuple-constraints graph)
        ;; The counting indexes too (GH #363): an empty BUILT map per
        ;; declaration, as OPEN-GRAPH leaves them, so the first commit
        ;; counts into it instead of marking the maps stale and the first
        ;; count query pays no scan.
        (install-count-indexes graph))
      ;; After the builds above, as in OPEN-GRAPH: what a slave was sent
      ;; during them could be counted by their scan and by its own apply
      ;; (GH #550).
      (start-replication graph :package package)
      (setf (graph-open-p graph) t)
      graph)))

(alexandria:define-constant +store-files+
    '("heap.dat" "schema.dat" "graph.img") :test #'equal
  :documentation "Files only a store writes: a disk store's heap and
schema, a memory store's schema and image (GH #587).")

(defun %refuse-a-store-at (location)
  "Signal STORE-ALREADY-EXISTS-ERROR when directory LOCATION holds any of
+STORE-FILES+.  For the makes, before they write anything (GH #587)."
  ;; Or the note of a restore that was cut: the next open would put
  ;; the old checkpoint over what is made here (GH #10120).
  (when (or (some (lambda (name)
                    (probe-file (concatenate 'string location name)))
                  +store-files+)
            (%read-restoring-note location))
    (error 'store-already-exists-error :location location)))

(defun %remove-made-store-files (location)
  "Delete the +STORE-FILES+ under LOCATION, for a make that aborted
before it made a store: %REFUSE-A-STORE-AT found none, so the make
wrote them.  A retried make then runs (GH #587)."
  (dolist (name +store-files+)
    (let ((file (concatenate 'string location name)))
      (when (probe-file file)
        (ignore-errors (%delete-file file))))))

(defun make-graph (name location &key master-p slave-p master-host
                                   replication-port replication-key package
                                   replay-txn-dir (buffer-pool-p t)
                                   (buffer-pool-size 100000)
                                   (vertex-buckets 8)
                                   (edge-buckets 8)
                                   (heap-size *default-heap-size*)
                                   (index-size *default-index-size*)
                                   (keep-revisions 0)
                                   (spatial-precision 7)
                                   (spatial-max-cells +spatial-insert-max-cells+)
                                   replication-filter
                                   peer-role origin-id peer-host
                                   export-predicate device-registry merge-policy
                                   reference-classes (peer-schema-version '(1 0))
                                   (index-backend *index-backend*)
                                   spatial-index-backend
                                   (system-clock *system-clock*)
                                   recovery-policy
                                   (durability :flushed)
                                   (log-keep-size :default))
  "Create a brand-new graph named NAME with its on-disk files under the
directory LOCATION, register it (so LOOKUP-GRAPH and *GRAPH* can find it), and
return it.  The directory is created if necessary and must not already contain
a graph; use OPEN-GRAPH to reopen an existing one.

Keyword arguments:
  :MASTER-P / :SLAVE-P    create a replication master or slave.  Both require
                          :REPLICATION-PORT; a slave also requires :MASTER-HOST.
  :REPLICATION-PORT, :REPLICATION-KEY, :MASTER-HOST, :REPLAY-TXN-DIR
                          replication configuration (see Chapter 10 of the
                          manual).
  :PACKAGE                with :REPLAY-TXN-DIR, required: the package the
                          snapshot's symbols are read in.
  :DURABILITY             the level of a commit that asks for none: :FLUSHED
                          (default; its record is on the disk when it
                          returns), :STRICT (and before anybody can read
                          it), or :RELAXED (within *LOG-FLUSH-INTERVAL*).
                          OPEN-GRAPH takes it too; the store does not
                          record it.  See the manual, chapter 5, on when
                          a commit is on the disk.
  :LOG-KEEP-SIZE          the octets of its commit log that a master or
                          a hub keeps for slaves or devices that are
                          away, or NIL for every segment.  A hub's
                          default is *LOG-KEEP-SIZE*, a master's NIL.
                          OPEN-GRAPH takes it too; the store does not
                          record it (the manual, chapter 16).
  :BUFFER-POOL-P          whether to start the shared node buffer pool (default T).
  :BUFFER-POOL-SIZE       buffer pool size (default 100000).
  :VERTEX-BUCKETS / :EDGE-BUCKETS
                          initial linear-hash bucket counts (default 8).
  :HEAP-SIZE / :INDEX-SIZE
                          initial sizes (bytes) of the heap and indexes regions
                          (default *DEFAULT-HEAP-SIZE* / *DEFAULT-INDEX-SIZE*).
                          Both grow on demand, so these are only starting sizes.
  :SPATIAL-PRECISION      default geohash precision of the spatial index grids
                          (default 7, ~150 m cells; 9 ~ 5 m).  Each index persists
                          its own precision in spatial-indexes.dat and reopens at
                          it, so this is the value NEW indexes are created with.
                          See Chapter 13.
  :INDEX-BACKEND          ordered-map engine for this graph's heap-backed indexes
                          (views, :unique, spatial): :SKIP-LIST (default) or
                          :BPLUS-TREE (mmap B+ tree -- better cold-cache locality,
                          faster reads and writes, ~2x smaller).  Defaults to the
                          global *INDEX-BACKEND*.  Each index also records its own
                          backend, so OPEN-GRAPH reopens existing indexes with the
                          engine they were written with regardless of this; the
                          value here governs indexes CREATED on this graph.  Wire
                          it from your app's own config.  See
                          docs/bplus-tree-experiment.md.
  :SPATIAL-INDEX-BACKEND  engine for SPATIAL indexes specifically, overriding
                          :INDEX-BACKEND for them alone.  NIL (default) means
                          follow :INDEX-BACKEND.  Use it to keep B+ trees for
                          views and :UNIQUE while spatial indexes use the skip
                          list: a spatial query is a handful of SHORT prefix
                          range scans (one per covering geohash cell, most
                          returning nothing), and the B+ tree's range-scan
                          advantage is per ENTRY, so it does not survive that
                          shape -- measured ~600 KB consed for a zero-row query
                          vs ~115 KB on the skip list, and slower at every corpus
                          size (GH #91).  Governs only NEWLY created spatial
                          indexes; existing ones reopen on their persisted tag.
  :REPLICATION-FILTER     (slaves only) a predicate (NODE) -> boolean; the slave
                          applies only replicated writes whose node it accepts,
                          so it holds just a subset (e.g. its own region).
                          See MAKE-SPATIAL-REPLICATION-FILTER.
  :SYSTEM-CLOCK           the image-level epoch clock (GH #168) this
                          store's transactions allocate ids from, or NIL
                          (the default, via *SYSTEM-CLOCK*) to keep this
                          store's own counter -- the pre-#168 behaviour.
                          Attaching raises the clock above this store's
                          persisted highest id.
  :RECOVERY-POLICY       :DERIVABLE or :AUTHORED, persisted to policy.dat
                          (GH #170); NIL (default) writes nothing, so an
                          absent file -- STORE-RECOVERY-POLICY's :AUTHORED
                          default -- is what a plain MAKE-GRAPH call gets.
                          OPEN-SHADOW-GRAPH :FAST-LOAD gates on this via the
                          shadow's copied policy.dat.

GRAPH-DB:*SYSTEM-DIRECTORY* must be set before calling this: type-ids are
assigned from the registry that lives there, so that one symbol names one id
in every store of the system (GH #186).  SYSTEM-DIRECTORY-REQUIRED is
signalled when it is NIL -- there is deliberately no per-graph fallback.

A .dirty marker file is written on creation; always CLOSE-GRAPH to flush data
to disk and remove it.  If LOCATION already holds a .dirty marker (a live
holder, or a crashed store), STORE-NOT-CLOSED-CLEANLY-ERROR is signalled
before anything is created (GH #246); if it holds a closed store's files,
STORE-ALREADY-EXISTS-ERROR (GH #587)."
  ;; Type-ids come from the system's registry, which lives in
  ;; *SYSTEM-DIRECTORY*; refuse rather than mint ids no peer agrees with
  ;; (GH #186).
  (unless *system-directory*
    (error 'system-directory-required :operation 'make-graph))
  (when (and replay-txn-dir (not slave-p))
    (error ":REPLAY-TXN-DIR is only for slave graphs"))
  ;; Replay runs BEFORE the clock attaches, so replayed nodes would get
  ;; ids from the local counter -- the very audit-class bug #168 exists
  ;; to prevent.  Refuse before any side effect (GH #180).
  (when (and slave-p replay-txn-dir system-clock)
    (error "MAKE-GRAPH: :REPLAY-TXN-DIR cannot be combined with a ~
:SYSTEM-CLOCK (yours may come implicitly from *SYSTEM-CLOCK*): replay ~
would mint ids from the store's local counter before the clock ~
attaches.  Create the clocked graph first, then replay into it once it ~
is open (GH #180)."))
  ;; Here, before anything is written: a make that fails in the replay
  ;; leaves .dirty, and the corrected retry is refused (GH #611).
  (when (and replay-txn-dir (not (find-package package)))
    (error "MAKE-GRAPH: :REPLAY-TXN-DIR needs :PACKAGE, the package the ~
snapshot's symbols are read in; ~S names none (GH #611)." package))
  (when (and (or slave-p master-p) (not replication-port))
    (error ":REPLICATION-PORT is required for master and slave graphs"))
  (when (and slave-p (not master-host))
    (error ":MASTER-HOST required for slave graphs"))
  ;; Peer replication (hub-and-spoke) is a separate transport from master/slave.
  (when (and peer-role (or master-p slave-p))
    (error ":PEER-ROLE is mutually exclusive with :MASTER-P / :SLAVE-P"))
  (when (and peer-role (not (member peer-role '(:hub :device))))
    (error ":PEER-ROLE must be :HUB or :DEVICE, got ~S" peer-role))
  (when (and (eq peer-role :device) (null origin-id))
    (error "a :DEVICE peer-graph requires a hub-minted :ORIGIN-ID"))
  ;; A slashless namestring keeps LOCATION as a FILE pathname, so every
  ;; (make-pathname :defaults (location graph)) sidecar -- transaction-
  ;; id.dat above all -- lands in the store's PARENT directory instead
  ;; of inside it.  Normalize once, before any use (GH #222).
  (setq location (namestring (%directory-pathname location)))
  (check-durability durability)
  (check-log-keep-size log-keep-size)
  ;; A store replacement a crash cut short (GH #570): never build over it.
  (when (eq (%recover-store-replacement location) :restored)
    (error "MAKE-GRAPH: ~A holds a store again, put back after a crash; ~
open it instead." location))
  (when (%replacement-leftover-p location)
    (error "MAKE-GRAPH: ~A is what a compaction of another store left; ~
remove it, or make the graph elsewhere." location))
  ;; A .dirty under LOCATION means a live holder or a crashed store --
  ;; creating over either is wrong.  Refuse before any side effect
  ;; (GH #246); previously this surfaced as a raw FILE-ERROR after
  ;; heap/table/index files had already been created.
  (when (probe-file (format nil "~A.dirty" location))
    (error 'store-not-closed-cleanly-error
           :location location :found (store-stop-kind location)))
  ;; A cleanly closed store has no .dirty: building over it reset its
  ;; heap's allocation, and the next open wrote over its nodes (GH #587).
  (%refuse-a-store-at location)
  ;; GH #224: STATE (%GRAPH-OPEN-STATE) is what %MAKE-GRAPH-1 updates
  ;; as it goes; DONE distinguishes a clean return from a non-local
  ;; exit.  The original condition always propagates unchanged.
  (let ((state (make-%graph-open-state)) (done nil))
    (unwind-protect
        (prog1
            (let ((g (%make-graph-1 name location state
                                    :master-p master-p :slave-p slave-p
                                    :master-host master-host
                                    :replication-port replication-port
                                    :replication-key replication-key
                                    :package package
                                    :replay-txn-dir replay-txn-dir
                                    :buffer-pool-p buffer-pool-p
                                    :buffer-pool-size buffer-pool-size
                                    :vertex-buckets vertex-buckets
                                    :edge-buckets edge-buckets
                                    :heap-size heap-size
                                    :index-size index-size
                                    :keep-revisions keep-revisions
                                    :spatial-precision spatial-precision
                                    :spatial-max-cells spatial-max-cells
                                    :replication-filter replication-filter
                                    :peer-role peer-role
                                    :origin-id origin-id
                                    :peer-host peer-host
                                    :export-predicate export-predicate
                                    :device-registry device-registry
                                    :merge-policy merge-policy
                                    :reference-classes reference-classes
                                    :peer-schema-version peer-schema-version
                                    :index-backend index-backend
                                    :spatial-index-backend spatial-index-backend
                                    :system-clock system-clock
                                    :recovery-policy recovery-policy
                                    :durability durability
                                    :log-keep-size log-keep-size)))
              ;; A slave, or a store replayed from a log, holds what its
              ;; source wrote: not stamped as today's (#636 spec 4.5).
              (unless (or slave-p replay-txn-dir)
                (stamp-store-migration-record g))
              g)
          (setf done t))
      (unless done
        (%abort-graph-open state)
        ;; Aborted before the graph existed, the files are no store yet.
        ;; Past that, the store is whole and OPEN-GRAPH opens it (#224).
        (unless (%gos-graph state)
          (%remove-made-store-files location))))))

(define-condition recovery-policy-mismatch-warning (warning)
  ;; A named class rather than a bare STRING WARN, so a caller (or a test)
  ;; can HANDLER-BIND on it specifically instead of on every CL:WARNING
  ;; OPEN-GRAPH might ever signal (GH #170 Task 4, fix round 1).
  ((location :initarg :location
             :reader recovery-policy-mismatch-warning-location)
   (requested :initarg :requested
              :reader recovery-policy-mismatch-warning-requested)
   (on-disk :initarg :on-disk
            :reader recovery-policy-mismatch-warning-on-disk))
  (:report (lambda (c s)
             (format s "OPEN-GRAPH ~A: :RECOVERY-POLICY ~S disagrees with ~
policy.dat's ~S; the file wins."
                     (recovery-policy-mismatch-warning-location c)
                     (recovery-policy-mismatch-warning-requested c)
                     (recovery-policy-mismatch-warning-on-disk c)))))

(defun %open-graph-1
    (name location state &key master-p slave-p master-host
                              replication-port replication-key package
                              buffer-pool-p gc-heap-p buffer-pool-size
                              accept-versions keep-revisions
                              regenerate-views peer-role origin-id
                              peer-host export-predicate device-registry
                              merge-policy reference-classes
                              peer-schema-version index-backend
                              spatial-index-backend spatial-precision
                              spatial-max-cells system-clock shadow-p
                              recovery-policy initial-accepting-state
                              if-not-closed durability replication-filter
                              log-keep-size restore-p)
  ;; Private body of OPEN-GRAPH (GH #224): everything that opens an fd
  ;; or registers the graph lives here, wrapped by OPEN-GRAPH's
  ;; UNWIND-PROTECT.  STATE is a (RAW . GRAPH) cons this function
  ;; updates as it goes, so an abort mid-way still knows what to tear
  ;; down -- see %ABORT-GRAPH-OPEN.
  (ensure-directories-exist location)
  (let ((path (pathname location))
        (dirty-file (format nil "~A/.dirty" location))
        (schema-file (format nil "~A/schema.dat" location)))
    (unless (probe-file path)
      (error "Unable to open graph location ~A" path))
    ;; Files that are not trusted are put back from the store's
    ;; checkpoint before one of them is read, on the caller's own
    ;; word to recover (store-restore.lisp, GH #10120).  What follows
    ;; then finds this boot's marker: the open after a kill.
    (unless shadow-p
      ;; Or were put back by an open that then failed: its note says
      ;; so, and this open is the one that tells.
      (let ((id (or (restore-at-open location
                                     (and restore-p
                                          (eq if-not-closed :recover))
                                     :device-p (eq peer-role :device))
                    (%read-restored-note location))))
        (when id
          ;; What a device pulled since the checkpoint is gone: also
          ;; when another role's open finished a device's cut restore.
          (when (or (eq peer-role :device) (%device-store-p location))
            (%mark-device-restored location))
          (setf (%gos-restored state) (list id 0)))))
    ;; Before anything is touched: the next open is told the same.
    (when (probe-file (format nil "~A/tx/~A" location *log-in-doubt-name*))
      (error 'log-behind-data-error
             :location (format nil "~A/tx/" location)))
    (when (probe-file dirty-file)
      (let ((found (store-stop-kind location)))
        (unless (eq if-not-closed :recover)
          (error 'store-not-closed-cleanly-error :location location
                                                 :found found))
        ;; GH #518: the caller vouches that no live process holds the
        ;; store.  The marker stays until this open writes its own.
        (log:warn "~A was not closed cleanly; opening it to recover."
                  location)
        ;; No checkpoint to restore yet: the open says so and goes on
        ;; (GH #10118; the checkpoint design, section 16, point 4).
        (when (eq found :power-loss)
          (warn 'files-not-trusted-warning :location location
                                           :found found)))
      (setf (%gos-inherited-marker state) t))
    ;; The marker before this open's first write, and on the disk: an
    ;; open rewrites the schema and may build indexes again before it
    ;; recovers (GH #10118; the checkpoint design, section 16).
    ;; Not where no store is: that open fails below, and leaves the
    ;; folder as it found it.  The slot first: a write that fails part
    ;; way is taken away by the abort.
    (when (and (not (%gos-inherited-marker state))
               (probe-file (%store-file location "heap.dat")))
      (setf (%gos-marker state) location)
      (%write-marker location))
    (log:info "Opening graph.")
    (when buffer-pool-p
      (log:info "Initializing buffer pool.")
      (ensure-buffer-pool buffer-pool-size))
    (let (heap vertex-table edge-table indexes ve-index-in ve-index-out
          vev-index graph spatial-unsettled-p)
      ;; GH #224: same STATE-tracking as MAKE-GRAPH -- MAKE-INSTANCE
      ;; evaluates its initarg value-forms before it runs, so push each
      ;; opened resource as soon as it is bound.
      (setq heap (open-memory (format nil "~A/heap.dat" path)
                              :accept-versions accept-versions))
      (push heap (%gos-raw state))
      (setq vertex-table (open-lhash (format nil "~A/vertex/" path)))
      (push vertex-table (%gos-raw state))
      (setq edge-table (open-lhash (format nil "~A/edge/" path)))
      (push edge-table (%gos-raw state))
      (setq indexes (open-memory (format nil "~A/indexes.dat" path)
                                 :accept-versions accept-versions))
      (push indexes (%gos-raw state))
      (setq ve-index-in (open-ve-index
                         (format nil "~A/ve-index-in/" path)))
      (push ve-index-in (%gos-raw state))
      (setq ve-index-out (open-ve-index
                          (format nil "~A/ve-index-out/" path)))
      (push ve-index-out (%gos-raw state))
      (setq vev-index (open-vev-index (format nil "~A/vev-index/" path)))
      (push vev-index (%gos-raw state))
      (setq graph
            (make-instance
             (cond (slave-p 'slave-graph)
                   (master-p 'master-graph)
                   (peer-role 'peer-graph)
                   (t 'graph))
             :graph-name name
             :location path
             :index-backend index-backend
             :spatial-index-backend spatial-index-backend
             :views
             #+sbcl (make-hash-table :synchronized t)
             #+ccl (make-hash-table :shared t)
             #+lispworks (make-hash-table :single-thread nil)
             #+ecl (make-hash-table #+graph-db-ecl-sync-hash :synchronized
                                     #+graph-db-ecl-sync-hash t)
             :cache
             (make-id-table :synchronized t :weakness :value)
             :replication-key replication-key
             :replication-port replication-port
             :vertex-table vertex-table
             :edge-table edge-table
             :heap heap
             :indexes indexes
             :ve-index-in ve-index-in
             :ve-index-out ve-index-out
             :vev-index vev-index))
      ;; GRAPH now owns every resource above via its own slots -- hand
      ;; cleanup off to the GRAPH-based path in %ABORT-GRAPH-OPEN.  Set
      ;; %GOS-GRAPH BEFORE clearing %GOS-RAW (GH #224 review M2): if an
      ;; async interrupt lands between the two SETFs, RAW staying non-
      ;; NIL a moment longer only costs a redundant (IGNORE-ERRORS-
      ;; wrapped) close, where the other order would drop every
      ;; resource from STATE entirely.
      (setf (%gos-graph state) graph (%gos-raw state) nil)
      (let ((*graph* graph))
        (setf (vertex-index graph)
              (open-type-index (format nil "~A/vertex-index.dat" path) heap))
        (setf (edge-index graph)
              (open-type-index (format nil "~A/edge-index.dat" path) heap))
        ;; (MVCC: no lhash value-finalizer; read paths materialize node bytes
        ;; under a read pin -- see ENSURE-NODE-BYTES.)
        (let ((creating-on-open-p (not (probe-file schema-file))))
          (if creating-on-open-p
              (init-schema graph)
              (progn
                (setf (schema graph)
                      (cl-store:restore schema-file))
                ;; Locks aren't persisted; rebuild the per-class rw-locks for
                ;; the restored types (otherwise schema-class-locks is nil and
                ;; def-vertex/def-edge and with-*-locked-class fail -- #32).
                (restore-schema-locks (schema graph))
                ;; Fail CLEARLY when the schema's classes are not in this
                ;; image, before anything mutates and before .dirty is
                ;; written -- not with GC-HEAP's bare CLASS-NOT-FOUND and a
                ;; stranded recovery prompt (GH #144).
                (%check-schema-classes-loaded graph)))
          ;; GH #170 Task 4: policy.dat is authoritative once it exists --
          ;; a supplied :RECOVERY-POLICY that disagrees only WARNS, never
          ;; overwrites it.  Absent, it is persisted only on the same
          ;; creating-on-open branch MAKE-GRAPH's create path corresponds
          ;; to; a genuine reopen with no file leaves it absent (:AUTHORED).
          (if (probe-file (%policy-file path))
              (let ((on-disk (store-recovery-policy path)))
                (when (and recovery-policy (not (eq recovery-policy on-disk)))
                  (warn 'recovery-policy-mismatch-warning
                        :location path :requested recovery-policy
                        :on-disk on-disk)))
              (when (and recovery-policy creating-on-open-p)
                (set-store-recovery-policy path recovery-policy))))
        (setf (schema-lock (schema graph)) (make-recursive-lock))
        ;; MVCC: optional override of the persisted graph-wide keep-revisions.
        (when keep-revisions
          (setf (schema-keep-revisions (schema graph)) keep-revisions))
        (update-schema graph)
        (let ((interrupted (nth-value 1 (restore-views graph))))
          ;; Reconcile the declarative view registry against the
          ;; restored views (issue #49): keep unchanged persisted indexes
          ;; O(1), rebuild changed ones.  Runs after RESTORE-VIEWS (and
          ;; UPDATE-SCHEMA) so the node types the views scan are already
          ;; instantiated.  :REGENERATE-VIEWS forces a full rebuild.
          (install-views graph)
          (if regenerate-views
              (regenerate-all-views graph)
              ;; A view whose B+ tree a killed process was writing
              ;; came back with no index (GH #528).  INSTALL-VIEWS has
              ;; regenerated it if it is declared in this image; one
              ;; that only views.dat knows still has none.
              (loop for (class-name . view-name) in interrupted
                    for view = (lookup-view graph class-name view-name)
                    when (and view (null (view-skip-list view)))
                      do (regenerate-view graph class-name view-name))))
        (setf (graph-default-spatial-precision graph) (or spatial-precision 7))
        (setf (graph-default-spatial-max-cells graph) (or spatial-max-cells +spatial-insert-max-cells+))
        ;; Spatial indexes: reopen from the v5 sidecar by root address (no node
        ;; scan, and -- critically -- no fresh allocation orphaning last run's
        ;; ordered maps in a region GC-HEAP never sweeps).
        (if (multiple-value-bind (restored-p unsettled-p)
                (restore-spatial-index-roots graph)
              ;; Settled below, after the replay (GH #10030).
              (setf spatial-unsettled-p (and restored-p unsettled-p))
              restored-p)
            (report-degraded-spatial-indexes graph)
            (progn
              ;; No current sidecar: a fresh graph, a pre-v3 one whose single
              ;; index must be re-derived per (owner . slot), a v3 one whose
              ;; multipolygon cells predate GH #103, or a v4 one whose entries
              ;; carry no type tag (GH #104).  Index only -- node data is
              ;; untouched and nothing is re-fetched.
              (when (probe-file (spatial-index-root-file (location graph)))
                (log:info "Spatial index sidecar is pre-v3; re-deriving per-class ~
                           indexes from live node geometries (index only)."))
              ;; REBUILD-SPATIAL-INDEXES persists the completed sidecar itself; a
              ;; trailing save here would just be a redundant duplicate.  This
              ;; matters more than usual on THIS path: it is the automatic pre-v3
              ;; migration that runs before .DIRTY is written below, so a crash
              ;; here must leave the sidecar readable as INCOMPLETE, not as a
              ;; complete-looking empty one -- see SAVE-SPATIAL-INDEX-ROOTS.
              (rebuild-spatial-indexes graph)))
        ;; Reconcile the declared :SPATIAL-PRECISION against what just came back:
        ;; rebuild any index whose declared grid precision no longer matches the
        ;; persisted one (a mixed-precision index would silently miss on query).
        ;; This CREATES nothing -- indexes are lazy, on first geometry-valued
        ;; insert -- it only re-grids one already-present when its declaration
        ;; changed while the graph was closed.
        (install-spatial-indexes graph)
        ;; Vector segments (Phase 2 step 6): reopen-or-rebuild, same story as
        ;; the spatial index.  Runs after UPDATE-SCHEMA so node classes are
        ;; instantiated/finalized, and before the graph starts taking writes.
        (restore-vector-segments graph)
        ;; Before recovery writes, if no marker is there yet.  One a
        ;; recovering open found stays as it is until the open is done:
        ;; an open that fails leaves what it said (GH #518, #10118).
        (unless (or (%gos-inherited-marker state) (%gos-marker state))
          (setf (%gos-marker state) location)
          (%write-marker location))
        ;; The TM must exist BEFORE this graph is published to *GRAPHS*/
        ;; the open-store vector below (GH #170, I4) -- but it starts at
        ;; :OPENING, not INITIAL-ACCEPTING-STATE directly (review round
        ;; 3): publication happens before RECOVER-TRANSACTIONS and every
        ;; rebuild step below it, so a racing name-lookup writer could
        ;; otherwise pin AND commit against a mid-recovery graph.
        ;; :OPENING admits pins (every rebuild/recovery scan below runs
        ;; under WITH-READ-PIN) but refuses new transactions with reason
        ;; :OPENING -- RECOVER-TRANSACTIONS itself creates none: it
        ;; applies RECOVERY-TRANSACTION instances directly via APPLY-
        ;; TRANSACTION, bypassing CREATE-TRANSACTION entirely, and its
        ;; CALL-WITH-TRANSACTION-LOCK method is a no-op ("No locking
        ;; during recovery").  The flip to INITIAL-ACCEPTING-STATE runs
        ;; at the very end of this function, once GRAPH-OPEN-P is T.
        (setf (transaction-manager graph)
              (make-instance 'transaction-manager
                             :graph graph
                             :accepting-p :opening))
        (setf (graph-shadow-p graph) shadow-p
              (graph-durability graph) durability)
        (note-log-keep-size graph log-keep-size)
        (if shadow-p
            ;; Unregistered: STORE-ID still comes from the registry (v8 ids
            ;; minted here must carry the live store's tag) but never
            ;; publishes to the open-store vector -- RESOLVE-NODE-GRAPH must
            ;; keep resolving that tag to the LIVE graph (GH #170).
            (when *system-directory*
              (setf (store-id graph) (store-registry-intern name)))
            (progn
              (setf (gethash name *graphs*) graph)
              (%register-open-store graph)))
        ;; GH #224 review C1: from here on, recovery/rebuild can write
        ;; real data against this (possibly pre-existing) store's heap;
        ;; %ABORT-GRAPH-OPEN must not delete .dirty past this point.
        (setf (%gos-mutated state) t)
        ;; From here to a clean close the spatial sidecar is not
        ;; settled, whatever becomes of .dirty (GH #10030).
        (save-spatial-index-roots graph)
        ;; A slave's filter, before the replay: that applies what its
        ;; log holds above its mark, and a record without the filter
        ;; would bring what the slave is not to hold (GH #10078).
        (when (and slave-p replication-filter)
          (setf (replication-filter graph) replication-filter))
        ;; A peer's state, before the replay: that puts an op the feed
        ;; lacks in the feed, records it as applied, and gives a node it
        ;; creates to its author (GH #555).
        (when peer-role
          (setf (peer-role graph) peer-role
                (origin-id graph) origin-id
                (peer-host graph) peer-host
                (export-predicate graph) export-predicate
                (merge-policy graph) merge-policy
                (device-registry graph) device-registry
                (reference-classes graph) reference-classes
                (peer-schema-version graph) peer-schema-version
                ;; B1/PT-8: recover the durable Lamport clock (monotonic
                ;; across restarts -- a reset would lose LWW races on
                ;; post-restart writes).
                (lamport-counter graph) (load-lamport-counter graph)
                ;; B2b: recover per-field Lamport stamps (v1 in-memory snapshot).
                (field-stamps graph) (load-field-stamps graph)
                ;; #6: recover the :ORIGIN-scope per-node origin partitions.
                (node-origins graph) (load-node-origins graph)
                ;; B3: recover the durable conflict records for the review
                ;; surface.
                (peer-conflicts graph) (load-peer-conflicts graph)
                ;; GH #151: refused pushes, durable on both roles.
                (peer-rejections graph) (load-peer-rejections graph)
                ;; WP-3: open the applied-op-id index (create it if this
                ;; peer-graph predates the index, so reopening an older graph
                ;; upgrades cleanly).
                (applied-op-ids graph)
                (let ((loc (format nil "~A/applied-ops/" path)))
                  (if (probe-file (format nil "~Astruct.dat" loc))
                      (open-lhash loc)
                      (make-lhash :location loc :buckets 8))))
          (peer-observe-rejections graph))
        ;; The unique and ordered indexes are reopened BEFORE the replay
        ;; below: a replayed write is applied to the registry's indexes,
        ;; and with the registry still empty it went into fresh ones that
        ;; the restore then replaced (GH #520).  The replay's adds are
        ;; idempotent, so a rebuild or a build by scan may precede it too.
        ;;
        ;; Unique constraints (issue #6): reopen the persistent unique
        ;; skip-lists from the sidecar (durable, no scan); rebuild from
        ;; nodes only if there is no sidecar, and write the roots then.
        (unless (restore-unique-index-roots graph)
          (rebuild-unique-indexes graph)
          (save-unique-index-roots graph))
        ;; General ordered indexes: same reopen-or-rebuild story as unique.
        (unless (restore-secondary-index-roots graph)
          (rebuild-secondary-indexes graph)
          (save-secondary-index-roots graph))
        ;; Build any def-index'd index not covered by the sidecar (declared before
        ;; this graph existed, or added since the last close); no-op otherwise.
        (install-secondary-indexes graph)
        ;; Same for a :unique slot the sidecar lacks (GH #599), and for a
        ;; def-unique'd constraint (GH #107).
        (install-unique-slot-constraints graph)
        (install-unique-tuple-constraints graph)
        ;; A non-empty WAL tail means this open is a CRASH RECOVERY: the .txn files
        ;; RECOVER-TRANSACTIONS is about to replay were durable but never cleanly
        ;; applied.  Capture that BEFORE the replay marks/consumes them.
        ;; A flagged file is one of a kill's traces only where the store
        ;; was not closed (GH #10027).
        ;; The log is opened by any role: a store that was a plain one
        ;; may hold a record that is not applied (GH #10077).  The
        ;; checkpoint's id first: the log is kept above it, by this
        ;; open's retirement too (checkpoint.lisp, GH #10119).
        (setf (graph-checkpoint-id graph)
              (%sweep-checkpoints (location graph)))
        (open-store-log graph)
        (check-replay-role graph)
        (let ((crash-recovery-p (and (or (if (%gos-inherited-marker state)
                                             (transaction-files graph)
                                             (recovery-transaction-files
                                              graph))
                                         (commit-log-replay-due-p graph))
                                     t))
              (count-scan-p nil))
          ;; The count roots are reopened before the replay too, and
          ;; the count journal says whether the replay may settle the
          ;; counts or a scan must (GH #521).
          (setf count-scan-p
                (prepare-count-recovery
                 graph crash-recovery-p
                 :untrusted (and (%gos-restored state) t)))
          (delete-left-files (transaction-manager graph) :wait t)
          ;; The .txn files first: where both are, the files are older.
          (let ((*replay-segment-rebuilds* '()))
            (recover-transactions graph)
            (let ((replayed (replay-commit-log graph)))
              (when (%gos-restored state)
                (setf (second (%gos-restored state)) replayed)))
            (rebuild-mismatched-segments graph))
          ;; What the store holds now may go from its log (GH #10080).
          (if (uses-commit-log-p graph)
              (retire-log-at-open graph)
              (close-store-log graph))
          ;; The heap is collected where a leak can be: on a recovering
          ;; open, or when the caller asks.  GC-HEAP walks every node,
          ;; so a clean open leaves it out (GH #510).  After the
          ;; replay: before it the store is part-way through a
          ;; transaction, and a deleted node's versions, freed here,
          ;; are what the replay then chains to (GH #524).
          (when (if (eq gc-heap-p :recovery) crash-recovery-p gc-heap-p)
            (gc-heap graph))
          ;; RE-SEED: the TM was constructed (GH #170, I4) BEFORE this
          ;; replay ran, so its TX-ID-COUNTER was seeded from the
          ;; PRE-recovery highest-transaction-id.  Each replayed write
          ;; goes through APPLY-TRANSACTION, which persists a higher
          ;; watermark to disk for every recovered .txn file -- but never
          ;; touches TX-ID-COUNTER itself (recovery ids come from the
          ;; .txn filename, not the counter).  Without this, the first
          ;; post-open transaction mints an id from the stale counter,
          ;; colliding with an id a replayed transaction already used.
          ;; As TRANSACTION-MANAGER's own INITIALIZE-INSTANCE :AFTER does;
          ;; safe mid-open, no concurrency yet (GH #170, review round 2).
          ;;
          ;; The SAME :AFTER method also derives REPLICATION-LOG-FILE
          ;; from that (then pre-recovery) counter value -- re-seeding
          ;; TX-ID-COUNTER alone left the log file's own NAME advertising
          ;; the stale, lower minimum id it would actually contain, a
          ;; range gap for APPLICABLE-REPLICATION-LOGS (transaction-log-
          ;; streaming.lisp derives ranges from filenames) on every
          ;; master/peer crash-recovery open.  Re-derive it too, from the
          ;; now-current counter, with the exact same expression (GH
          ;; #170, review round 3).
          (when crash-recovery-p
            (let ((tm (transaction-manager graph)))
              (setf (tx-id-counter tm) (first-tx-id graph))
              (setf (replication-log-file tm)
                    (replication-log-pathname graph (tx-id-counter tm)))))
          ;; The spatial index restored above came from a sidecar written at the
          ;; last CLEAN close -- it predates the writes just replayed, and its
          ;; histogram cannot be repaired by replay, because replay's idempotent
          ;; (add-unless-present) inserts hit cells that may already be on disk and
          ;; so skip %COUNT-CELL.  A too-fine clamp would then silently miss a
          ;; coarsely-stored geometry.  Re-derive every spatial index from the now-
          ;; authoritative (replayed) nodes; this reconstructs the histogram exactly
          ;; and re-persists the sidecar.  So too where no log file is left: a
          ;; process killed between commits leaves none, and the sidecar says
          ;; that no clean close wrote it (GH #10030).  After a clean close the
          ;; fast sidecar restore above stands untouched.  (This is
          ;; why the commit path no longer writes the sidecar on a coarsening or an
          ;; index creation: crash-correctness comes from this rebuild, not from
          ;; CL-STORE I/O under the transaction-manager lock.)
          (when (or crash-recovery-p spatial-unsettled-p)
            ;; Nothing to re-derive where no node can hold a geometry:
            ;; the rebuild would walk every node for nothing (GH #521).
            (when (%graph-may-hold-geometry-p graph)
              (rebuild-spatial-indexes graph)))
          ;; Counting indexes (GH #361, #521): rebuilt by scan where the
          ;; replay could not settle them, then any declaration the
          ;; sidecar did not cover is built.
          (finish-count-recovery graph count-scan-p)))
      ;; A kill between the two raises of a change without a record
      ;; left tx/'s count ahead (store-gate.lisp, GH #10120).
      (when (%gos-inherited-marker state)
        (settle-unlogged-count location))
      (when slave-p
        (setf (master-host graph) master-host))
      ;; TRANSACTION-MANAGER is already installed -- see above, before the
      ;; *GRAPHS* registration (GH #170, I4).
      (when system-clock
        (attach-to-system-clock graph system-clock))
      (ensure-directories-exist (persistent-transaction-directory graph))
      (init-replication-log graph)
      (unless shadow-p
        (start-replication graph :package package))
      (setf (graph-open-p graph) t)
      ;; Flip from :OPENING to the caller's requested state now that
      ;; GRAPH-OPEN-P is T and every rebuild/recovery step above has run
      ;; -- the mid-open window closes here, last, not at construction
      ;; (GH #170, review round 3).
      ;; Recovered: the marker found becomes this open's own (GH #10118).
      (when (%gos-inherited-marker state)
        (%write-marker location))
      (%set-accepting-p (transaction-manager graph) initial-accepting-state)
      graph)))

(defun store-closed-cleanly-p (location)
  "True when the store under directory LOCATION holds no .dirty marker:
its last close completed, or it was never opened.  NIL while a process
has it open and after one died with it open; the marker cannot tell
those apart (GH #518)."
  (not (probe-file
        (merge-pathnames ".dirty"
                         (%directory-pathname location)))))

(declaim (ftype (function (t) t)
                read-store-migration-record
                store-migration-candidates
                stamp-store-migration-record
                %clear-store-migration-in-progress
                %directory-empty-p
                store-migration-name)
         (ftype (function (t &key (:phase t)) t) pending-store-migrations)
         (ftype (function (t &key (:phase t) (:limit t)) t) migrate-store)
         (ftype (function (t t t) t) %set-store-migration-in-progress)
         (ftype (function (t t &key (:except t) (:flush t)) t)
                %copy-directory-tree))

(defun open-graph (name location &key master-p slave-p master-host replication-port
                   replication-key package (buffer-pool-p t)
                   (gc-heap-p :recovery)
                   (buffer-pool-size 100000)
                   (accept-versions (list +storage-version+
                                          +log-storage-version+))
                   keep-revisions regenerate-views
                   peer-role origin-id peer-host
                   export-predicate device-registry merge-policy
                   reference-classes (peer-schema-version '(1 0))
                   (index-backend *index-backend*)
                   spatial-index-backend
                   ;; Default geohash precision for spatial indexes CREATED on this
                   ;; graph (MAKE-GRAPH takes the same keyword).  Existing indexes
                   ;; reopen at their own persisted precision from the v3 sidecar,
                   ;; so this governs only indexes created after the open -- and,
                   ;; for a pre-v3 graph, the ones its migration re-derives.
                   (spatial-precision 7)
                   (spatial-max-cells +spatial-insert-max-cells+)
                   (system-clock *system-clock*)
                   shadow-p recovery-policy
                   (initial-accepting-state t)
                   (if-not-closed :error)
                   (if-migration-pending :error)
                   (migration-backup nil migration-backup-p)
                   (durability :flushed)
                   (log-keep-size :default)
                   replication-filter)
  "Open the existing graph named NAME whose files live under directory
LOCATION, register it, and return it.  Use this to reopen a graph created
earlier with MAKE-GRAPH; the keyword arguments mirror MAKE-GRAPH's, including
:SYSTEM-CLOCK -- attaching raises the clock above this store's persisted
highest id (the spec §6 watermark).

Signals STORE-NOT-CLOSED-CLEANLY-ERROR if LOCATION holds a .dirty marker,
which means the graph was not closed cleanly and must be recovered first.
After a killed process: delete the marker and reopen -- OPEN-GRAPH then
runs recovery itself (see RECOVER-TRANSACTIONS and the backup/recovery
chapter).  After a power loss (STORE-STOP-KIND says which) the files may
be torn, and a marker deleted by hand vouches for them (GH #10118).  With
:IF-NOT-CLOSED :RECOVER (the default is :ERROR) the open proceeds over
the marker instead and recovers; STORE-CLOSED-CLEANLY-P asks beforehand.
Trap: the caller then vouches that no live process holds the store --
the marker cannot tell a crash from a second holder, and two holders
corrupt it (GH #518).  Outstanding
transactions are recovered on open.  :GC-HEAP-P says when the on-disk
heap is collected (GC-HEAP, a walk of every node): :RECOVERY, the
default, only on an open that recovers transactions; T on every open;
NIL never (GH #510).  Trap: space leaked by a crash that left no
transaction file stays until an open or a call asks for it.  Views are
reconciled against their declarative definitions and kept as-is unless changed
(see DEF-VIEW); pass :REGENERATE-VIEWS T to force-rebuild every view on open.
Always CLOSE-GRAPH when finished.

*SYSTEM-DIRECTORY* must be set: reopening replays the schema and may assign
ids to types added since (GH #186).

:SHADOW-P T opens an unregistered shadow generation (GH #170,
OPEN-SHADOW-GRAPH): the graph is never placed in *GRAPHS*, never
published to the open-store vector (%REGISTER-OPEN-STORE is skipped;
STORE-ID is still interned from the registry, directly, so v8 ids
minted here carry the live store's tag), and replication is never
started.

:RECOVERY-POLICY (GH #170) is only a HINT here, unlike MAKE-GRAPH: if
LOCATION already carries a policy.dat, that file is authoritative --
this keyword is ignored (a value that disagrees with the file signals
RECOVERY-POLICY-MISMATCH-WARNING, a WARNING, but the file still wins)
rather than silently rewritten out from under whatever wrote it.  It
is persisted only when LOCATION is being
created-on-open (no schema.dat yet, the same condition INIT-SCHEMA
below branches on) -- a genuine reopen of an existing graph with no
policy.dat leaves it absent (STORE-RECOVERY-POLICY's :AUTHORED
default), it does not retroactively opt that graph in.

:INITIAL-ACCEPTING-STATE (GH #170, review finding I4) is the state this
call leaves the graph in once it returns -- e.g. SHADOW-STORE's reopen
passes :READ-ONLY so the returned graph never briefly comes up fully
writable.  The fresh TRANSACTION-MANAGER itself always starts at
:OPENING (review round 3), not this value directly: :OPENING is what is
in force, before the graph is registered in *GRAPHS*, for every
rebuild/recovery step this call runs internally, refusing a racing
external writer with STORE-NOT-ACCEPTING-ERROR reason :OPENING while
still admitting the read pins those internal steps themselves take.
Only once GRAPH-OPEN-P is T, at the very end, does ACCEPTING-P flip to
INITIAL-ACCEPTING-STATE.  Defaults to T (ordinary opens end up fully
accepting, as before).

:REPLICATION-FILTER is a slave's, as MAKE-GRAPH takes it.  Give it here
and not after the open: the open applies what the slave's log holds
above its mark, and would apply it unfiltered (GH #10078)."
  (unless *system-directory*
    (error 'system-directory-required :operation 'open-graph))
  (when (and peer-role (or master-p slave-p))
    (error ":PEER-ROLE is mutually exclusive with :MASTER-P / :SLAVE-P"))
  (when (and peer-role (not (member peer-role '(:hub :device))))
    (error ":PEER-ROLE must be :HUB or :DEVICE, got ~S" peer-role))
  (when (and (eq peer-role :device) (null origin-id))
    (error "a :DEVICE peer-graph requires a hub-minted :ORIGIN-ID"))
  ;; A slashless namestring keeps LOCATION as a FILE pathname, so every
  ;; (make-pathname :defaults (location graph)) sidecar -- transaction-
  ;; id.dat above all -- lands in the store's PARENT directory instead
  ;; of inside it.  Normalize once, before any use (GH #222).
  (setq location (namestring (%directory-pathname location)))
  (check-durability durability)
  (check-log-keep-size log-keep-size)
  ;; A store replacement a crash cut short (GH #570).
  (%recover-store-replacement location)
  (check-type if-not-closed (member :error :recover))
  (check-type if-migration-pending (member :error :migrate :open))
  (labels ((do-open (inc)
             (let ((state (make-%graph-open-state)) (done nil))
               (unwind-protect
                   (prog1
                       (%open-graph-1
                        name location state
                        :master-p master-p :slave-p slave-p
                        :master-host master-host
                        :replication-port replication-port
                        :replication-key replication-key
                        :package package
                        :buffer-pool-p buffer-pool-p
                        :gc-heap-p gc-heap-p
                        :buffer-pool-size buffer-pool-size
                        :accept-versions accept-versions
                        :keep-revisions keep-revisions
                        :regenerate-views regenerate-views
                        :peer-role peer-role
                        :origin-id origin-id
                        :peer-host peer-host
                        :export-predicate export-predicate
                        :device-registry device-registry
                        :merge-policy merge-policy
                        :reference-classes reference-classes
                        :peer-schema-version peer-schema-version
                        :index-backend index-backend
                        :spatial-index-backend spatial-index-backend
                        :spatial-precision spatial-precision
                        :spatial-max-cells spatial-max-cells
                        :system-clock system-clock
                        :shadow-p shadow-p
                        :replication-filter replication-filter
                        :recovery-policy recovery-policy
                        :initial-accepting-state initial-accepting-state
                        :if-not-closed inc
                        :restore-p (eq if-not-closed :recover)
                        :durability durability
                        :log-keep-size log-keep-size)
                     (setf done t)
                     ;; Last, with the store open: a handler that
                     ;; leaves has the store all the same.
                     (let ((restored (%gos-restored state)))
                       (when restored
                         (%clear-restored-note location)
                         (warn 'store-restored-warning
                               :location location
                               :checkpoint (first restored)
                               :replayed (second restored)))))
                 (unless done (%abort-graph-open state))))))
    ;; Step 1: :SLAVE-P or :SHADOW-P skips the migration check (#636).
    (when (or slave-p shadow-p)
      (return-from open-graph (do-open if-not-closed)))
    ;; Step 2: read record; .dirty + :in-progress + :migrate recovers.
    (let* ((rec (read-store-migration-record location))
           (in-prog (getf rec :in-progress))
           (dirty-p (probe-file (format nil "~A.dirty" location)))
           (inc (if (and dirty-p in-prog (eq if-migration-pending :migrate))
                    :recover
                    if-not-closed))
           ;; Step 3: open.
           (graph (do-open inc))
           (returned nil))
      (unwind-protect
           (progn
             (when (and (null (store-migration-candidates location))
                        (null in-prog))
               (setf returned t)
               (return-from open-graph graph))
             ;; Step 4: ask pending :before-serving steps.
             (let ((pending (pending-store-migrations
                             graph :phase :before-serving)))
               (when (and (null pending) (null in-prog))
                 (setf returned t)
                 (return-from open-graph graph))
               ;; Step 5: :ERROR or :OPEN.
               (case if-migration-pending
                 (:error
                  (close-graph graph :snapshot-p nil)
                  (error 'store-migration-pending
                         :location location
                         :steps (or (mapcar #'store-migration-name pending)
                                    (when in-prog
                                      (list (getf in-prog :step))))))
                 (:open
                  (setf returned t)
                  (return-from open-graph graph)))
               ;; Step 6: :MIGRATE with no :IN-PROGRESS.
               (unless in-prog
                 (unless migration-backup-p
                   (close-graph graph :snapshot-p nil)
                   (error ":MIGRATION-BACKUP is required with ~
                           :IF-MIGRATION-PENDING :MIGRATE"))
                 (when migration-backup
                   (when (and (probe-file migration-backup)
                              (not (uiop:directory-exists-p migration-backup)))
                     (close-graph graph :snapshot-p nil)
                     (error ":MIGRATION-BACKUP ~A exists and is not a directory"
                            migration-backup))
                   (when (and (uiop:directory-exists-p migration-backup)
                              (not (%directory-empty-p migration-backup)))
                     (close-graph graph :snapshot-p nil)
                     (error ":MIGRATION-BACKUP ~A exists and is not empty"
                            migration-backup)))
                 (%close-and-clear-marker graph :snapshot-p nil)
                 (when migration-backup
                   ;; The way back, on the disk before a step runs;
                   ;; a checkpoint is of no use to it.
                   (%copy-directory-tree location migration-backup
                                         :except '("checkpoints")
                                         :flush t))
                 (setf graph (do-open if-not-closed))
                 (let ((bak-str (when migration-backup
                                  (namestring
                                   (%directory-pathname
                                    migration-backup)))))
                   ;; The store is open and registered: past its gate.
                   (with-store-gate (graph)
                     (%set-store-migration-in-progress
                      location
                      (store-migration-name (first pending))
                      bak-str))))
               ;; Step 7: :IN-PROGRESS already present.
               (when (and in-prog migration-backup-p)
                 (let ((rec-bak (getf in-prog :backup))
                       (arg-bak (when migration-backup
                                  (namestring
                                   (%directory-pathname
                                    migration-backup)))))
                   (unless (equal rec-bak arg-bak)
                     (warn "Ignoring :MIGRATION-BACKUP ~A; ~
                            using recorded backup ~A"
                           arg-bak rec-bak))))
               ;; Step 8: run :before-serving migrations and clear :in-progress.
               (migrate-store graph :phase :before-serving)
               (with-store-gate (graph)
                 (%clear-store-migration-in-progress location))
               (setf returned t)
               graph))
        (unless returned
          (when graph
            (ignore-errors (close-graph graph :snapshot-p nil))))))))

(defvar *unflushed-files* nil
  "The files the CLOSE-GRAPH that is running could not save.")

(defun %flush-closed-store (graph)
  "Flush the files of GRAPH, which is closed, that a checkpoint holds:
without its marker a store has to be whole on the disk.  A flush that
fails counts as lost writes, and the marker stays (GH #10118; the
checkpoint design, section 6)."
  (unless *unflushed-files*
    (handler-case (flush-store-files (location graph))
      (error (c)
        (log:error "CLOSE-GRAPH ~A: its files could not be flushed: ~A"
                   (location graph) c)
        (push (namestring (location graph)) *unflushed-files*)))))

(defun %settle-dirty-marker (graph)
  "Delete the .dirty marker of GRAPH, which is closed, unless the close lost
writes.  Returns the error CLOSE-GRAPH is to signal, or NIL."
  (let ((dirty-file (format nil "~A/.dirty" (location graph))))
    (if *unflushed-files*
        (progn
          ;; Someone may have deleted it (GH #246).
          (ignore-errors
           (unless (probe-file dirty-file) (%touch-file dirty-file)))
          (make-condition 'close-lost-writes-error
                          :location (location graph)
                          :files (reverse *unflushed-files*)))
        ;; Attempt-and-catch, not probe-then-delete, so there is no TOCTOU
        ;; window (GH #246).
        (handler-case
            (progn (%delete-file dirty-file)
                   ;; If this fails the marker may come back with the
                   ;; power: the safe side (GH #10118).
                   (ignore-errors
                    (%posix-fsync-directory
                     (%store-root (location graph))))
                   nil)
          (error (c)
            (cond ((probe-file dirty-file)
                   (make-condition 'dirty-marker-left-error
                                   :location (location graph) :cause c))
                  (t
                   (warn 'dirty-marker-already-gone-warning
                         :location (location graph))
                   nil)))))))

(defmethod close-graph :around ((graph graph) &key)
  "Settle the .dirty marker once every other method has run, a peer's
:AFTER among them, and only then signal what was lost (GH #10021).  A graph
that is closed already is left alone: its store may be open again.  A
checkpoint that is being taken is waited for, but from inside a write of
the store, which that checkpoint waits for: then
CHECKPOINT-INSIDE-WRITE-ERROR (CALL-WITH-CHECKPOINT-LOCK, GH #10119)."
  (with-checkpoint-lock (graph)
    (if (graph-open-p graph)
        (let* ((*unflushed-files* nil)
               (values (multiple-value-list
                        (handler-bind
                            ((flush-failed-warning
                               (lambda (c)
                                 (push (namestring (flush-failed-path c))
                                       *unflushed-files*)
                                 (muffle-warning c))))
                          (call-next-method))))
               (snapshot-problem (second values))
               (problem (progn (%flush-closed-store graph)
                               (%settle-dirty-marker graph))))
          ;; Warn only after the close is COMPLETE, so it cannot be mistaken
          ;; for the close having failed -- and never swallow it silently: the
          ;; caller asked for a snapshot and did not get one.
          (when (and snapshot-problem (null *unflushed-files*))
            (warn "CLOSE-GRAPH: ~A closed cleanly, but its snapshot did not ~
                   complete: ~A.  The graph's on-disk data is intact; the next ~
                   REPLAY will start from an older snapshot plus more journal."
                  (graph-name graph) snapshot-problem))
          (when problem (error problem))
          (values-list values))
        (values graph nil))))

(defun %close-and-clear-marker (graph &key (snapshot-p t))
  "CLOSE-GRAPH, for a caller that goes on with the closed store's files: a
marker the close could not delete is tried for up to *FOLDER-WAIT* seconds
more, and then DIRTY-MARKER-LEFT-ERROR goes on.  Returns GRAPH (GH #10009)."
  (handler-case (close-graph graph :snapshot-p snapshot-p)
    (dirty-marker-left-error (problem)
      (let ((marker (format nil "~A/.dirty" (location graph)))
            (deadline (+ (get-internal-real-time)
                         (* *folder-wait* internal-time-units-per-second))))
        (loop
          (sleep 0.1)
          (when (handler-case (progn (%delete-file marker :wait nil) t)
                  (error () (not (probe-file marker))))
            (return))
          (when (<= deadline (get-internal-real-time))
            (error problem))))))
  graph)

(defmethod close-graph ((graph graph) &key (snapshot-p t)
                                        (snapshot-keep *snapshot-keep*))
  "Cleanly close GRAPH: stop replication, flush and unmap all on-disk
structures (heap, indexes, vertex/edge tables), remove the .dirty marker, and
deregister it.  With :SNAPSHOT-P true (the default) a snapshot backup is taken
first; SNAPSHOT-KEEP, an integer, is passed to it as :KEEP, so the complete
snapshots beyond that many newest are deleted once it is written (GH #441).
Must be called with *GRAPH* bound to GRAPH (the snapshot path relies on
it).  Failing to close a graph leaves its .dirty marker in place, forcing
recovery on the next OPEN-GRAPH.

Signals CLOSE-LOST-WRITES-ERROR, once GRAPH is closed, when some of it could
not be saved; .dirty then stays.  Signals DIRTY-MARKER-LEFT-ERROR when all
was saved and only the marker could not be deleted (GH #10021).

Returns (values GRAPH SNAPSHOT-PROBLEM).  SNAPSHOT-PROBLEM is NIL on the
ordinary path; otherwise the condition the snapshot signalled, or
:DATA-INTEGRITY-ISSUES when it declined to run -- see the handler below for why
a snapshot failure does NOT abort the close (GH #120)."
  (let ((snapshot-problem nil))
    (when (graph-open-p graph)
      (stop-replication graph)
      ;; Guard by identity, not name alone: a shadow (GH #170) shares its
      ;; live store's GRAPH-NAME but was never the one *GRAPHS* maps that
      ;; name to, so closing it must not evict the live graph's entry.
      (when (eq graph (gethash (graph-name graph) *graphs*))
        (remhash (graph-name graph) *graphs*))
      (%unregister-open-store graph)
      ;; Unique constraints (#6): persist the on-disk unique skip-lists' roots
      ;; while the heap is still open, so OPEN can reopen them without a scan.
      ;; No-op on a memory graph.
      ;;
      ;; These saves are deliberately NOT guarded the way the snapshot below is
      ;; (GH #120).  They write atomically (temp + rename, #63), so a failure
      ;; leaves the PREVIOUS sidecar naming the PREVIOUS roots; closing past
      ;; that and deleting .dirty would let the next open adopt roots that no
      ;; longer match the index, with no recovery pass to catch it.  A missing
      ;; snapshot costs replay time; a stale index root is silently wrong.
      ;; The retired-map free among them IS guarded, on purpose: those pages
      ;; are unreachable either way, so failing to reclaim them must not stop
      ;; the sidecar saves around it (GH #361).
      (save-unique-index-roots graph)
      (save-secondary-index-roots graph)
      ;; Counting indexes (GH #361, R8): a stale close would persist
      ;; under-counted maps marked built, and the flag is not persisted.
      ;; On a device EVERY pull marks them stale, so a pull and a clean
      ;; close with no count query between them is the ordinary case.
      ;; The rebuild retires the stale maps, the free below reclaims
      ;; them, the save then persists correct roots.
      (when (count-indexes-stale-p graph)
        (rebuild-count-indexes graph))
      ;; Free the maps a rebuild retired -- this is the one moment no
      ;; reader can be mid-cursor -- and only then persist the live
      ;; maps' roots.
      (%free-retired-count-maps graph)
      (save-count-index-roots graph)
      ;; Spatial indexes (v3 sidecar): the addresses are already durable from
      ;; creation, but the precision histogram is only in RAM, so this close is
      ;; what makes the coarsest-precision clamp survive the reopen intact.
      (save-spatial-index-roots graph :settled t)
      ;; A failed snapshot must NOT abort the close (GH #120).  For a DISK graph
      ;; the snapshot is a LOGICAL BACKUP; durability is the heap/lhash mmaps
      ;; plus the transaction journal.  Aborting here leaves every mmap open and
      ;; .dirty on disk -- forcing recovery on intact data -- and the
      ;; graph is already deregistered above, so nothing can find it to retry.
      ;; Losing a snapshot only means the next REPLAY starts from an older one
      ;; plus more journal.
      ;;
      ;; SERIOUS-CONDITION, not ERROR: SBCL's HEAP-EXHAUSTED-ERROR is a
      ;; STORAGE-CONDITION, which is NOT an ERROR subtype -- and heap exhaustion
      ;; on a large graph is the failure this guard exists for (GH #119).
      ;;
      ;; A memory-graph never reaches this: it overrides SNAPSHOT to NIL and
      ;; checkpoints in a CLOSE-GRAPH :BEFORE method, where an image that
      ;; cannot be written fails the close (memory-graph.lisp).
      (when snapshot-p
        (log:info "Snapshotting ~A" graph)
        (handler-case
            ;; :DATA-INTEGRITY-ISSUES is a RETURN value, not a condition, and
            ;; was discarded here -- so a graph with integrity problems closed
            ;; with no snapshot taken and no sign of it.  Surfaced the same way.
            (let ((result (snapshot graph :keep snapshot-keep)))
              (when (eq result :data-integrity-issues)
                (setf snapshot-problem :data-integrity-issues)))
          (serious-condition (c)
            (setf snapshot-problem c)
            (log:error "Snapshot of ~A FAILED (~A).  Closing anyway: the ~
                        on-disk data is intact without it, and aborting the ~
                        close would strand the mmaps and leave .dirty set."
                       graph c))))
      ;; Every reader is done: free what the maps' removals deferred
      ;; (GH #637).
      (%close-heap-indexes graph)
      (when (type-index-p (vertex-index graph))
        (log:info "Closing ~A" (vertex-index graph))
        (close-type-index (vertex-index graph)))
      (when (type-index-p (edge-index graph))
        (log:info "Closing ~A" (edge-index graph))
        (close-type-index (edge-index graph)))
      (when (vev-index-p (vev-index graph))
        (log:info "Closing ~A" (vev-index graph))
        (close-vev-index (vev-index graph)))
      (when (ve-index-p (ve-index-in graph))
        (log:info "Closing ~A" (ve-index-in graph))
        (close-ve-index (ve-index-in graph)))
      (when (ve-index-p (ve-index-out graph))
        (log:info "Closing ~A" (ve-index-out graph))
        (close-ve-index (ve-index-out graph)))
      (when (lhash-p (vertex-table graph))
        (log:info "Closing ~A" (vertex-table graph))
        (close-lhash (vertex-table graph)))
      (when (lhash-p (edge-table graph))
        (log:info "Closing ~A" (edge-table graph))
        (close-lhash (edge-table graph)))
      ;; Vector segments (Phase 2 step 6): close every registered segment (each
      ;; marks itself clean on close, read back by RESTORE-VECTOR-SEGMENTS as
      ;; the open-as-is-vs-rebuild decision on the next open).
      (maphash (lambda (k seg) (declare (ignore k)) (close-vector-segment seg))
               (vector-segments graph))
      (clrhash (vector-segments graph))
      (close-count-journal graph)
      (when (memory-p (indexes graph))
        (log:info "Closing ~A" (indexes graph))
        (close-memory (indexes graph)))
      (when (memory-p (heap graph))
        (log:info "Closing ~A" (heap graph))
        (close-memory (heap graph)))
      (setf (heap graph) nil
            (vertex-table graph) nil
            (edge-table graph) nil)
      (handler-case (settle-unmarked-files (transaction-manager graph))
        (older-transaction-unsettled-error (c)
          (log:error "The next open applies ~A again: it can be neither ~
marked nor deleted (~A)" (older-transaction-file c)
                         (older-transaction-cause c))))
      ;; Before the marker goes: a log that cannot be flushed leaves a
      ;; note, and the next open refuses (GH #10077).
      (close-store-log graph)
      (delete-left-files (transaction-manager graph) :wait t)
      (close-replication-log graph)
      (setf (graph-open-p graph) nil))
    (values graph snapshot-problem)))

;;; ---------------------------------------------------------------------------
;;; Peer replication (WP-3): applied-op-id dedup index lifecycle + API.
;;; The index is a durable op-id (16-byte uuid) -> lamport (uint64) lhash, checked
;;; before apply so a re-homed op bouncing back via the hub feed is not duplicated
;;; (design §3 #2, §6).  Created/opened in MAKE-GRAPH/OPEN-GRAPH (peer-role branch);
;;; closed here.
;;; ---------------------------------------------------------------------------

(defmethod close-graph :after ((graph peer-graph) &key (snapshot-p t))
  (declare (ignore snapshot-p))
  (flet ((save (persist file)
           ;; One that fails must not keep the others from being saved.
           (handler-case (funcall persist graph)
             (error (c)
               (log:error "~A was not saved: ~A" file c)
               (push (namestring file) *unflushed-files*)))))
    ;; B2b: the per-field Lamport stamps (v1 substrate persists on close).
    (save 'persist-field-stamps (field-stamps-file graph))
    ;; #6: the :ORIGIN-scope per-node origin partitions.
    (save 'persist-node-origins (node-origins-file graph))
    ;; Those two close their logs, unless they failed.
    (ignore-errors (close-peer-logs graph))
    ;; B3: the durable conflict records for the review surface.
    (save 'persist-peer-conflicts (peer-conflicts-file graph))
    ;; GH #151: refused pushes.
    (save 'persist-peer-rejections (peer-rejections-file graph)))
  (when (and (slot-boundp graph 'applied-op-ids)
             (lhash-p (applied-op-ids graph)))
    (close-lhash (applied-op-ids graph))
    (setf (applied-op-ids graph) nil))
  ;; A disk device's pull is safe now, sidecars and all, if all of it was
  ;; saved; a memory device's is with its checkpoint (GH #573).
  (unless (or *unflushed-files* (memory-graph-p graph))
    (clear-peer-pull-pending graph)))

(defgeneric op-applied-p (graph op-id)
  (:documentation "True if the authored op identified by OP-ID (a 16-byte uuid) has
already been applied to GRAPH, so a re-homed op bouncing back is not re-applied.")
  (:method ((graph peer-graph) op-id)
    (and (lhash-p (applied-op-ids graph))
         (lhash-get (applied-op-ids graph) op-id)
         t)))

(defgeneric record-applied-op (graph op-id lamport)
  (:documentation "Record that OP-ID has been applied to GRAPH, stamping LAMPORT (NIL
=> 0).  Idempotent.  WP-3 invariant (design §12 PT-3): callers must record within the
same committed transaction as the apply, so a crash cannot leave the index and the
graph disagreeing.")
  (:method ((graph peer-graph) op-id lamport)
    (let ((index (applied-op-ids graph))
          (v (or lamport 0)))
      ;; Single-writer on the apply path (design §6, PT-5), so check-then-write is
      ;; race-free here and avoids depending on DUPLICATE-KEY-ERROR (defined later
      ;; in the load order than this file).
      (if (lhash-get index op-id)
          (lhash-update index op-id v)
          (lhash-insert index op-id v)))
    op-id))
