(in-package :graph-db)

(defgeneric backup (object location &key include-deleted-p))

;;; ---------------------------------------------------------------------------
;;; Printing specialized vectors readably (issue #56).
;;;
;;; BACKUP prints a node as one s-expression with (FORMAT ... "~S"), so the
;;; standard printer decides how vectors look -- and it prints EVERY vector as
;;; #(...), throwing the element type away.  The restore reader then cannot tell
;;; an id (a byte vector) from a SINGLE-FLOAT embedding.
;;;
;;; The fix is an explicit, portable encoding we control both ends of: a vector
;;; whose element type is not T is wrapped, just before printing, in a
;;; BACKUP-VECTOR-LITERAL whose PRINT-OBJECT emits #V(<element-type> e1 e2 ...).
;;; RESTORE-SHARP-V-READER (transaction-restore.lisp) reads it back.
;;;
;;; Wrapping is done by a pre-pass rather than a PPRINT-DISPATCH entry because
;;; BACKUP binds *PRINT-PRETTY* to NIL, which disables pprint dispatch entirely.
;;; PRINT-OBJECT is honoured either way, including inside nested alists.
;;; ---------------------------------------------------------------------------

(defstruct (backup-vector-literal (:constructor make-backup-vector-literal (vector))
                                  (:copier nil))
  "Print-time wrapper: prints its VECTOR as #V(<element-type> e1 e2 ...)."
  (vector #() :read-only t))

(defparameter *backup-element-types*
  '((unsigned-byte 8) (signed-byte 8)
    (unsigned-byte 16) (signed-byte 16)
    (unsigned-byte 32) (signed-byte 32)
    (unsigned-byte 64) (signed-byte 64)
    single-float double-float bit character base-char)
  "Standard element-type specifiers tried, narrowest first, when canonicalizing
a vector's element type for a snapshot.  See %BACKUP-ELEMENT-TYPE-SPEC.")

(defun %backup-element-type-spec (vector)
  "A PORTABLE type specifier for VECTOR's element type.

ARRAY-ELEMENT-TYPE returns the implementation's OWN name for the upgraded type,
and printing that into a snapshot makes the snapshot implementation-specific:
ECL says EXT:BYTE8 where SBCL says (UNSIGNED-BYTE 8), and an ECL-written
snapshot then fails to READ on SBCL with \"Package EXT does not exist\" -- which
breaks snapshot+replay, the documented path for moving a graph between
implementations (an ECL field device backing up to an SBCL hub, say).

So map the upgraded type back to the standard specifier that upgrades to it and
print that instead.  Falls back to the raw ARRAY-ELEMENT-TYPE if nothing
matches, which is no worse than the old behaviour."
  (let ((et (array-element-type vector)))
    (or (find-if (lambda (spec) (equal (upgraded-array-element-type spec) et))
                 *backup-element-types*)
        et)))

(defmethod print-object ((object backup-vector-literal) stream)
  (let ((vector (backup-vector-literal-vector object)))
    (write-string "#V(" stream)
    (prin1 (%backup-element-type-spec vector) stream)
    (loop for element across vector
          do (write-char #\Space stream)
             (prin1 element stream))
    (write-char #\) stream)))

(defun %backup-literalize-struct (object)
  "A shallow copy of struct OBJECT with each slot value literalized, or OBJECT
itself when literalizing changed nothing.

Structs print as #S(...) and their slot values go through the same standard
printer as everything else, so a specialized vector reached only through a slot
-- a GEOMETRY's packed coordinate ring, say -- has to be walked too or it prints
as a bare #(...) and restores with element type T (geometry.lisp's WALK-RING
then matches nothing and GEOMETRY-BBOX returns NILs).

Unchanged slots are never written back, because on SBCL (SETF SLOT-VALUE) has
no writer for a :READ-ONLY slot and type-checks a slot with a declared :TYPE.
A struct that both constrains a slot AND stores a specialized vector in it
therefore still signals -- loudly, at backup time, which is the intended
trade against writing a snapshot that cannot be replayed.

Slot access is via the MOP, which GRAPH-DB :USEs per implementation
(package.lisp); CLASS-SLOTS over a STRUCTURE-CLASS is the same mechanism
cl-store-ecl.lisp relies on, and is verified on SBCL and ECL."
  (let ((changed nil))
    (dolist (slot (class-slots (class-of object)))
      (let* ((name (slot-definition-name slot))
             (old (slot-value object name))
             (new (backup-literalize old)))
        (unless (eq new old)
          (push (cons name new) changed))))
    (if (null changed)
        object
        (let ((copy (copy-structure object)))
          (loop for (name . new) in changed
                do (setf (slot-value copy name) new))
          copy))))

(defun %backup-literalize-list (list)
  "LIST, dotted or not, with each element and its end literalized; LIST
itself when nothing changed, else a copy that shares the cells past the
last change.  A loop: a slot may hold a list deeper than the stack
(GH #10000)."
  (let ((changed '()) (cell list))
    (loop while (consp cell)
          do (let ((new (backup-literalize (car cell))))
               (unless (eq new (car cell))
                 (push (cons cell new) changed)))
             (setf cell (cdr cell)))
    (let* ((end (backup-literalize cell))
           (same-end (eq end cell)))
      (if (and same-end (null changed))
          list
          (let ((rest (if same-end (cdr (car (first changed))) end))
                (stop (and same-end (car (first changed))))
                (copied '()))
            (setf changed (nreverse changed))
            (loop for c = list then (cdr c)
                  while (consp c)
                  do (push (if (eq c (car (first changed)))
                               (cdr (pop changed))
                               (car c))
                           copied)
                  until (eq c stop))
            (nreconc copied rest))))))

(defun backup-literalize (object)
  "OBJECT with every specialized vector wrapped for printing; OBJECT
ITSELF (EQ) when nothing inside needed wrapping -- the common case, and
it allocates nothing (GH #119).

A vector whose ARRAY-ELEMENT-TYPE is not T loses that type through the standard
#(...) printer, so it is wrapped in a BACKUP-VECTOR-LITERAL.  Strings are left
alone: they already print and read back correctly.  Conses, general (element
type T) vectors and structs are walked so that specialized vectors nested
inside a node's data alist are wrapped too.

The struct branch reads back through the standard #S(...) reader, so the struct
type must be defined -- and its name readable -- in the restoring image; see
RECREATE-GRAPH's :PACKAGE-NAME."
  (typecase object
    ;; Share where nothing changed (GH #119): most node data holds no
    ;; specialized vector, and copying every cons of every alist made
    ;; the printer walk a per-node allocation for nothing.  EQ results
    ;; propagate bottom-up, so the common case allocates zero.
    (cons (%backup-literalize-list object))
    (string object)
    (vector
     (if (eq (array-element-type object) t)
         (let ((copy nil))
           (dotimes (i (length object))
             (let ((new (backup-literalize (aref object i))))
               (unless (eq new (aref object i))
                 (unless copy
                   (setf copy (make-array (length object)))
                   (replace copy object))
                 (setf (aref copy i) new))))
           (or copy object))
         (make-backup-vector-literal object)))
    (structure-object (%backup-literalize-struct object))
    (t object)))

(defun write-backup-plist (plist stream)
  "Print PLIST as one readable snapshot line on STREAM.

Printed under standard syntax, not the caller's: a caller's print level or
length wrote # and ... into the recovery file, and a non-default float format
demoted every double on the way back in (GH #354).  Three deliberate
deviations: the caller's *PACKAGE* (symbols print relative to it, as
RECREATE-GRAPH's :PACKAGE-NAME expects), *PRINT-READABLY* NIL (see the header
of transaction-restore.lisp) and *PRINT-PRETTY* NIL."
  (let ((package *package*))
    (with-standard-io-syntax
      (let ((*package* package)
            (*print-readably* nil)
            (*print-pretty* nil))
        (format stream "~S~%" (backup-literalize plist))))))

(defmethod backup :around ((node node) location &key include-deleted-p)
  (when (or include-deleted-p (not (deleted-p node)))
    (call-next-method)))

(defmethod backup ((v vertex) (stream stream) &key include-deleted-p)
  (declare (ignore include-deleted-p))
  (let ((plist
         (list :v
               (type-of v)
               (when (slot-boundp v 'data)
                 (data v))
               :id (id v)
               :revision (revision v)
               :deleted-p (deleted-p v))))
    (write-backup-plist plist stream)))

(defmethod backup ((e edge) (stream stream) &key include-deleted-p)
  (declare (ignore include-deleted-p))
  (let ((plist
         (list :e
               (type-of e)
               (from e)
               (to e)
               (weight e)
               (when (slot-boundp e 'data)
                 (data e))
               :id (id e)
               :revision (revision e)
               :deleted-p (deleted-p e))))
    (write-backup-plist plist stream)))

(define-condition dangling-edge-warning (warning)
  ((edge-id :initarg :edge-id :reader dangling-edge-id)
   (endpoint-id :initarg :endpoint-id :reader dangling-edge-endpoint-id)
   (store-id :initarg :store-id :reader dangling-edge-store-id))
  (:report
   (lambda (c s)
     (format s "Backup includes edge ~A whose endpoint ~A is absent ~
here; its tag resolves to store ~A in THIS system's registry -- a ~
foreign-minted id may name that store unsoundly (GH #209).  The edge ~
is written, connectivity is preserved, and restoring it before the ~
endpoint's store is attached leaves it dangling (GH #169, spec sec.7)."
             (dangling-edge-id c) (dangling-edge-endpoint-id c)
             (dangling-edge-store-id c)))))

(defun %warn-if-dangling-endpoint (edge endpoint-id graph)
  "Signal DANGLING-EDGE-WARNING for ENDPOINT-ID when it is absent from
GRAPH's own table and either detached (registered, not open) or
resolved to a DIFFERENT open graph -- both cases leave it absent from
this backup file (GH #169, spec sec.7).  EDGE is still written either
way; this only reports the gap.  The named store is per THIS system's
registry -- a foreign-tagged id resolves unsoundly, so the report
hedges rather than asserts it (GH #209)."
  (unless (lookup-vertex endpoint-id :graph graph)
    (multiple-value-bind (endpoint-graph status store-id)
        (resolve-node-graph endpoint-id)
      (when (or (eq status :detached)
                (and (eq status :resolved) (not (eq endpoint-graph graph))))
        (warn 'dangling-edge-warning
              :edge-id (id edge) :endpoint-id endpoint-id
              :store-id store-id)))))

(defparameter +snapshot-header-line+ "(:SNAPSHOT-HEADER :FORMAT 1)"
  "First line of every snapshot written since GH #127.  Its PRESENCE is
what lets FIND-NEWEST-SNAPSHOT tell a truncated modern file (header, no
trailer) from a legacy one (no header, unverifiable).")

(defmethod backup ((graph graph) location &key include-deleted-p)
  (ensure-directories-exist location)
  (let ((count 0))
    ;; The implementation default DIVERGES -- SBCL errors, ECL silently
    ;; overwrites -- so a user's backup was destroyed on one and protected on the
    ;; other.  Pinned to :ERROR (GH #100).  Safe only now that no caller derives a
    ;; backup path from the clock; ECL's permissive default was what hid the
    ;; constant txn-log snapshot name.
    (with-open-file (out location :direction :output :if-exists :error)
      ;; Header first, completion trailer last (GH #127): the reader
      ;; skips both, and their PAIRING is what makes a snapshot
      ;; verifiable -- a file with the header and no trailer was cut
      ;; short, however it got that way.
      (write-line +snapshot-header-line+ out)
      ;; Each node's BACKUP drops a deleted node unless told (GH #643).
      (map-vertices (lambda (v)
                      (maybe-init-node-data v :graph graph)
                      (incf count)
                      (backup v out :include-deleted-p include-deleted-p))
                    graph :include-deleted-p include-deleted-p)
      ;; By the engine's liveness, not a walk's (GH #630): a snapshot
      ;; holds every edge, whatever an add-on hides from a walk.
      (let ((*edge-liveness-only* t))
        (map-edges (lambda (e)
                     (maybe-init-node-data e :graph graph)
                     (incf count)
                     (backup e out :include-deleted-p include-deleted-p)
                     (%warn-if-dangling-endpoint e (from e) graph)
                     (%warn-if-dangling-endpoint e (to e) graph))
                   graph :include-deleted-p include-deleted-p))
      (write-backup-plist (list :snapshot-complete :count count) out)
      (values count location))))

(defmethod check-data-integrity ((graph graph) &key include-deleted-p)
  (let ((*cache-enabled* nil)
        ;; Every edge, as a snapshot reads them (GH #630).
        (*edge-liveness-only* t))
    (let ((problems nil) (count 0))
      (map-vertices (lambda (v)
                      (incf count)
                      (when (= 0 (mod count 1000))
                        (format t ".")
                        (force-output))
                      (handler-case
                          (maybe-init-node-data v :graph graph)
                        (error (c)
                          (log:error "data integrity ~A: ~A" (string-id v) c)
                          (push (cons (string-id v) c) problems))))
                    graph :include-deleted-p include-deleted-p)
      (map-edges (lambda (e)
                      (incf count)
                      (when (= 0 (mod count 1000))
                        (format t ".")
                        (force-output))
                   (handler-case
                       (maybe-init-node-data e :graph graph)
                     (error (c)
                       (log:error "data integrity ~A: ~A" (string-id e) c)
                       (push (cons (string-id e) c) problems))))
                 graph :include-deleted-p include-deleted-p)
      (terpri)
      problems)))

;;; ---------------------------------------------------------------------------
;;; v1 -> v3 and v2 -> v3 migration (MVCC head growth; type-id widened, #166)
;;;
;;; v2 grew the node head 15 -> 31 bytes (commit-epoch + prev-pointer); v3
;;; widened type-id 2 -> 4 bytes, growing it again to 33.  Current code cannot
;;; open a v1 or v2 graph directly.  MIGRATE-GRAPH does a format-agnostic
;;; LOGICAL snapshot + replay: open the old graph read-only with a head shim
;;; matched to ITS OWN stamped version, BACKUP every live node to a
;;; pointer-free plist file, then MAKE-GRAPH a fresh v3 graph and
;;; RECREATE-GRAPH (replay) into it.  Precedent: the pre-58f87d6 UUID/hash
;;; change was migrated the same way (snapshot + replay).
;;; ---------------------------------------------------------------------------

(defparameter *migration-head-readers*
  '((1 . deserialize-node-head-v1)
    (2 . deserialize-node-head-v2))
  "Maps a pre-current STORAGE-VERSION byte to the *NODE-HEAD-READER*
MIGRATE-GRAPH must bind while opening a graph stamped with that version.  A
graph already at +STORAGE-VERSION+ needs no entry -- it reads with the live
DESERIALIZE-NODE-HEAD.")

(defun %migration-source-version (location)
  "The STORAGE-VERSION byte stamped in LOCATION's heap.dat, read directly --
no version gate, so MIGRATE-GRAPH can pick the matching head-reader before
OPEN-GRAPH's gate would refuse an old graph outright."
  (let ((mf (mmap-file (format nil "~A/heap.dat" (pathname location))
                       :create-p nil)))
    (unwind-protect
         (get-byte mf +memory-storage-version-offset+)
      (munmap-file mf))))

(defun %migration-source-version-reader (found)
  "The *NODE-HEAD-READER* to bind while OPEN-GRAPH reads a graph whose heap.dat
is stamped FOUND, or an error naming FOUND if this build cannot migrate it."
  (cond ((member found (list +storage-version+ +log-storage-version+))
         'deserialize-node-head)
        ((cdr (assoc found *migration-head-readers*)))
        (t (error "MIGRATE-GRAPH: storage format v~D has no known migration ~
path in this build (understands v1, v2, and the current v~D)."
                  found +storage-version+))))

(defun %migration-snapshot-file (name)
  "A per-run path for MIGRATE-GRAPH's intermediate snapshot.  A name-only path is
constant across runs, users and processes on a host, so one aborted migration left
a file that made every later migration of that name die with a bare FILE-EXISTS
naming a path the caller never chose (GH #98).

Uniqueness comes from a v4 UUID, not from the clock: GETTIMEOFDAY has no #+ecl
branch and returns NIL there, which would make every ECL path identical -- the
failure mode this function exists to prevent.  See GH #100."
  (format nil "~Amigrate-~A-~A.snapshot"
          (or #+sbcl (sb-ext:native-namestring (uiop:temporary-directory))
              "/tmp/")
          name (string-id (gen-v4-uuid))))

(defparameter +peer-sidecar-files+
  '("lamport.dat" "field-stamps.dat" "field-stamps.log" "node-origins.dat"
    "node-origins.log" "conflicts.dat" "rejections.dat" "pull-cursor.dat"
    "push-ack.dat" "resync-needed.dat")
  "The single-file peer-replication sidecars a store keeps beside its graph;
the others are APPLIED-OPS/ (an lhash directory) and DISCLOSED/ (a file for
each device of a hub, GH #569).  A clean close leaves no .log
(GH #10041).  Written by the peer-graph open/close paths in
graph.lisp, transactions.lisp, peer-merge.lisp and peer-streaming.lisp
(rejections, GH #151; the device's pull-cursor and push-ack, GH #503;
its mark of a full sync that is due, GH #573, #10121).")

(defun %carry-peer-sidecars (old-location new-location)
  "Copy the peer-replication sidecars present under OLD-LOCATION to
NEW-LOCATION verbatim: +PEER-SIDECAR-FILES+ and every file of APPLIED-OPS/ and
DISCLOSED/.
A logical replay carries nodes only, and OPEN-GRAPH recreates a missing
sidecar EMPTY -- a reset Lamport clock, an empty applied-op index -- which
shows up only at the next sync (GH #289).  Their keys are node ids, which
survive the replay, so the copies stay valid; APPLIED-OPS/struct.dat's
recorded location is stale after the copy and OPEN-LHASH resets it
(GH #143).  Returns the relative paths carried."
  (let ((old (%directory-pathname old-location))
        (new (%directory-pathname new-location))
        (carried '()))
    (flet ((carry (rel)
             (let ((src (merge-pathnames rel old)))
               (when (probe-file src)
                 (let ((dst (merge-pathnames rel new)))
                   (ensure-directories-exist dst)
                   ;; APPLIED-OPS/ is 2 GB long, nearly all holes (#10066).
                   (%copy-file-sparse src dst)
                   (push rel carried))))))
      (dolist (f +peer-sidecar-files+) (carry f))
      (dolist (name '("applied-ops/" "disclosed/"))
        (let ((directory (merge-pathnames name old)))
          (when (probe-file directory)
            (dolist (f (uiop:directory-files directory))
              (carry (concatenate 'string name (file-namestring f))))))))
    (nreverse carried)))

(defun %abandon-migration (graph directory kept)
  "Close GRAPH, which a failed MIGRATE-GRAPH was filling, and delete what is
in DIRECTORY, its native path, but the names in KEPT (GH #10001).  Signals
no error: the failure that led here is the one to report.  A store that
would not close is left, with its .dirty."
  (handler-case
      (progn (%close-and-clear-marker graph :snapshot-p nil)
             (%delete-contents directory kept))
    (error (c)
      (log:warn "MIGRATE-GRAPH: what a failed migration made was left: ~A"
                c))))

(defun migrate-graph (name old-location new-location
                      &key (package :graph-db) include-deleted-p
                           (delete-snapshot-p t) renumber-p
                           (snapshot-file (%migration-snapshot-file name)))
  "Migrate a pre-current (v1 or v2) graph at OLD-LOCATION to the current (v3)
on-disk format at NEW-LOCATION, returning (values NEW-GRAPH UNIFIED) -- the
new, open graph, and (under :RENUMBER-P T) the types whose several ids were
unified into one.  A source already in the current format is accepted
too: that makes this a logical copy, the way to import a store into
another system directory (pass :RENUMBER-P T so type-ids come from the
destination's registry).

Migration is a logical snapshot + replay: OLD-LOCATION's own stamped storage
version is read first, so the old graph is opened read-only with the head
shim that matches IT (15-byte v1, 31-byte v2), every live node is written to a
format-independent snapshot file, then a fresh v3 graph is created and the
snapshot replayed through the normal MAKE-VERTEX / MAKE-EDGE path.  A
peer-replicating store's sidecars -- Lamport clock, applied-op index, field
stamps, node origins, conflicts -- are then copied across verbatim, since
the replay carries nodes only and a missing sidecar would silently come up
empty at the next OPEN-GRAPH :PEER-ROLE (GH #289).

:RENUMBER-P decides which type-ids the new graph gets, and it is the one
guarantee here that is mode-dependent (GH #186, spec §10.1):

  NIL (default) -- the old graph's schema is copied across verbatim, so
    every type-id survives unchanged.  This is #166's format migration.  The
    new store's ids are then the SOURCE's per-graph ids and NOT this
    system's registry ids, so the migration deliberately leaves the registry
    untouched rather than claim ids for names it did not renumber.
  T -- every type-id is taken from the system registry instead, so the new
    store's ids mean the same thing in every other store of the system.
    This is how a populated system adopts global ids; seed the registry
    first with REGISTRY-SEED-FROM-STORES, which also says which stores need
    this.  A symbol the source's history left holding two ids unifies under
    one here, and is named in the second return value.

OLD-LOCATION's DATA -- its heap and its vertex/edge/index tables -- is left
untouched; it remains fully openable by an engine of its own (pre-migration)
version afterward, which is the rollback story: repoint at OLD-LOCATION rather
than restore from a snapshot.  It is NOT byte-for-byte identical, though:
snapshotting requires OPENing it, and that OPEN creates one new, empty
tx/replication-*.log file.  (schema.dat is no longer rewritten at all: the
schema replay is suppressed for both of this function's opens, so a type
declared in this image but absent from the source is not added to the source
either -- it would carry a registry id in a store whose every other id is
per-graph.  GH #186.)
This assumes OLD-LOCATION was closed cleanly and still has its index
sidecars: OPEN-GRAPH rebuilds a spatial, unique, or secondary index from a
live-node scan whenever its sidecar is absent (graph.lisp's
RESTORE-*-INDEX-ROOTS -> REBUILD-*-INDEXES), and REBUILD-UNIQUE-INDEXES
writes via UIX-PUT per node -- so a crashed source, or one from before its
sidecar existed, is modified further by this open.
NEW-LOCATION must not already hold a graph; a migration that fails deletes
what it made there, and nothing else, so it can be run again.  The CLOS
classes for the graph's node types must already be defined in this image
(load your DEF-VERTEX / DEF-EDGE forms first).  :INCLUDE-DELETED-P carries
tombstoned nodes across too; :DELETE-SNAPSHOT-P (default T) removes the
intermediate snapshot file on every exit, including a failed migration.

:SNAPSHOT-FILE defaults to a PER-RUN path under the temporary directory.  It is
deliberately not keyed on NAME alone: such a path is constant across runs, users
and processes on a host, so an aborted migration left a file behind that made
every later migration of that name fail with a bare FILE-EXISTS (GH #98).  Pass
an explicit path if you want a predictable one."
  (let ((old (uiop:directory-exists-p old-location))
        (new (uiop:directory-exists-p new-location)))
    (when (and old new (uiop:pathname-equal (truename old) (truename new)))
      (error "MIGRATE-GRAPH: old and new locations must differ (~A)"
             old-location)))
  (let ((old-schema nil))
    ;; The snapshot is removed on EVERY exit, not just the success path (GH #98):
    ;; an abort anywhere below used to leak it, and with the old name-only default
    ;; path that leaked file then broke the retry the user reaches for next.
    (unwind-protect
         (progn
           ;; 1. Open the old graph read-only, at ITS OWN version, and snapshot
           ;;    it logically.  The reader shim applies only to this read; the
           ;;    replay below always writes the current (v3) format.
           (let* ((found (%migration-source-version old-location))
                  (*node-head-reader* (%migration-source-version-reader found))
                  ;; Both opens: this function decides both schemas itself
                  ;; (see :RENUMBER-P above), and UPDATE-SCHEMA running first
                  ;; would mint registry ids for a schema thrown away on the
                  ;; next form -- and, on the source, write one into a store
                  ;; whose every other id is per-graph (GH #186).
                  (*schema-update-suppressed* t))
             (let ((old (open-graph name old-location
                                    ;; tolerate FOUND so a re-run is harmless
                                    :accept-versions
                                    (list found +storage-version+
                                          +log-storage-version+)
                                    :gc-heap-p nil :buffer-pool-p t
                                    :if-migration-pending :open)))
               (unwind-protect
                    (let ((*graph* old)) ;; map-vertices' all-types branch reads *graph*
                      (setq old-schema (schema old))
                      (log:info "MIGRATE-GRAPH: snapshotting v~D graph ~A -> ~A"
                                found old-location snapshot-file)
                      (backup old snapshot-file :include-deleted-p include-deleted-p))
                 (%close-and-clear-marker old :snapshot-p nil))))
           ;; 2. Create the v3 graph, install the schema (verbatim, or
           ;;    renumbered from the registry), replay.
           (let* ((directory (%directory-namestring-bare
                              (%directory-pathname new-location)))
                  ;; One path for the listing and the deletion.
                  (kept (when (%posix-directory-p directory)
                          (%posix-directory-names directory)))
                  (new (let ((*schema-update-suppressed* t))
                         (make-graph name new-location)))
                  (done nil))
             (unwind-protect
                 (multiple-value-bind (schema unified)
                     (if renumber-p
                         (renumber-schema old-schema (ensure-type-registry))
                         (values old-schema nil))
                   (setf (schema new) schema)
                   (restore-schema-locks (schema new))
                   (setf (schema-lock (schema new)) (make-recursive-lock))
                   (save-schema (schema new) new)
                   (when unified
                     (log:warn "MIGRATE-GRAPH: ~D type~:P in ~A held more ~
than one type-id; unified: ~S" (length unified) old-location unified))
                   (unless renumber-p
                     (log:warn "MIGRATE-GRAPH: ~A keeps ~A's per-graph ~
type-ids, which are NOT this system's registry ids (:RENUMBER-P NIL, #186)."
                               new-location old-location))
                   (log:info "MIGRATE-GRAPH: replaying snapshot ~
into v~D graph ~A" +storage-version+ new-location)
                   (recreate-graph new snapshot-file :package-name package)
                   (let ((carried (%carry-peer-sidecars old-location
                                                        new-location)))
                     (when carried
                       (log:info "MIGRATE-GRAPH: carried peer sidecars ~S"
                                 carried)))
                   (let ((src-rec (merge-pathnames
                                   "migrations.sexp"
                                   (%directory-pathname
                                    old-location)))
                         (dst-rec (merge-pathnames
                                   "migrations.sexp"
                                   (%directory-pathname
                                    new-location))))
                     (if (probe-file src-rec)
                         (%copy-file-sparse src-rec dst-rec)
                         (when (probe-file dst-rec)
                           (%delete-file dst-rec))))
                   (setf done t)
                   (values new unified))
               (unless done
                 (%abandon-migration new directory kept)))))
      (when delete-snapshot-p
        (ignore-errors (%delete-file snapshot-file))))))

;;; ---------------------------------------------------------------------------
;;; Replacing a store with one built beside it (GH #570).  Two renames, with a
;;; moment between them when the location is empty.  A marker in each
;;; directory names the store and says how far the replacement got, and
;;; OPEN-GRAPH and MAKE-GRAPH finish or undo one a crash cut short from those
;;; states alone; a directory without one is never deleted.
;;; ---------------------------------------------------------------------------

(defparameter +replacement-marker+ "replacement.dat"
  "The file in a directory of a store replacement: (STORE-NAME STATE).")

(defparameter +replacement-marker-temp+ "replacement.tmp"
  "A marker being written, renamed over +REPLACEMENT-MARKER+ when whole.")

(defvar *replacing-store* nil
  "The store directory %REPLACE-STORE is building a replacement of: its
build opens that store, and the recovery must leave the replacement be.")

(defun %directory-namestring-bare (directory)
  "DIRECTORY's native namestring without its last slash, for the OS."
  (string-right-trim "/" (%native-path directory)))

(defun %rename-directory (old new)
  "%POSIX-RENAME of directories named by pathnames or Lisp namestrings, with
or without a last slash."
  (flet ((bare (directory)
           (%directory-namestring-bare
            (%directory-pathname directory))))
    (%posix-rename (bare old) (bare new))))

(defun %native-directory (string)
  "The directory pathname the native path STRING names.  Trap: not
UIOP:PARSE-NATIVE-NAMESTRING's :ENSURE-DIRECTORY, which escapes a * in the
last name twice on SBCL."
  (uiop:parse-native-namestring
   (concatenate 'string (string-right-trim "/" string) "/")))

(defun %store-directory-name (directory)
  (car (last (pathname-directory directory))))

(defun %link-p (path)
  (and (%posix-readlink (%directory-namestring-bare path)) t))

(defun %store-directory (location)
  "The directory LOCATION names, as a replacement sees it: through the links
at its last component, dangling ones too, then realpath(3) when it exists.
NIL when it has no last name (\"../\").  Trap: not TRUENAME, which on SBCL
returns a dangling link itself and escapes a * in a name twice."
  (let ((directory (%directory-pathname location)))
    (loop repeat 32
          for target = (%posix-readlink (%directory-namestring-bare directory))
          while target
          do (setf directory
                   (merge-pathnames
                    (%native-directory target)
                    (uiop:pathname-parent-directory-pathname directory))))
    (let ((real (%posix-realpath (%directory-namestring-bare directory))))
      (when real
        (setf directory (%native-directory real))))
    (when (stringp (%store-directory-name directory))
      directory)))

(defun %replacement-sibling (store suffix)
  "The directory beside the STORE directory, named as it is with SUFFIX."
  (make-pathname :directory (append (butlast (pathname-directory store))
                                    (list (concatenate
                                           'string
                                           (%store-directory-name store)
                                           suffix)))
                 :name nil :type nil :version nil
                 :defaults store))

(defun %write-replacement-marker (directory store state)
  "Write DIRECTORY's marker of a replacement of STORE, whole or not at all."
  (let ((temp (merge-pathnames +replacement-marker-temp+ directory)))
    (with-open-file (out temp :direction :output :if-exists :supersede
                              :if-does-not-exist :create)
      (with-standard-io-syntax
        (prin1 (list (%store-directory-name store) state) out)))
    (%rename-file temp (merge-pathnames +replacement-marker+ directory))))

(defun %replacement-state (directory store)
  "The state DIRECTORY's marker records for a replacement of STORE, or NIL
when it holds none for that store.  A link is never a replacement's."
  (let ((file (merge-pathnames +replacement-marker+ directory)))
    (when (and (not (%link-p directory)) (probe-file file))
      (ignore-errors
       (with-open-file (in file)
         (with-standard-io-syntax
           (let ((*read-eval* nil))
             (destructuring-bind (name state) (read in)
               (when (equal name (%store-directory-name store))
                 state)))))))))

(defun %replacement-claim (directory store)
  "What DIRECTORY says of a replacement of STORE: its marker's state when
the marker names STORE, :UNREADABLE when it holds a marker, or may, that
cannot be read, else NIL (absent, a link, or another store's marker)."
  (when (and (not (%link-p directory)) (uiop:directory-exists-p directory))
    (handler-case
        (when (member +replacement-marker+
                      (%posix-directory-names
                       (%directory-namestring-bare directory))
                      :test #'string=)
          (with-open-file (in (merge-pathnames +replacement-marker+
                                               directory))
            (with-standard-io-syntax
              (let ((*read-eval* nil))
                (destructuring-bind (name state) (read in)
                  (when (equal name (%store-directory-name store))
                    state))))))
      (error () :unreadable))))

(defun %replacement-debris-p (directory)
  "True when DIRECTORY holds nothing but, at most, a marker being written:
what a kill leaves before a marker is whole or after it is deleted."
  (and (not (%link-p directory))
       (every (lambda (name) (equal name +replacement-marker-temp+))
              (%posix-directory-names (%directory-namestring-bare
                                       directory)))))

(defun %remove-replacement-debris (directory)
  "Remove DIRECTORY when it is debris, with rmdir(2): never anything more."
  (when (and (uiop:directory-exists-p directory)
             (%replacement-debris-p directory))
    (let ((bare (%directory-namestring-bare directory)))
      (when (%posix-directory-names bare)
        (%posix-unlink (concatenate 'string bare "/"
                                    +replacement-marker-temp+)))
      (ignore-errors (%posix-rmdir bare)))))

(defun %delete-contents (directory &optional keep)
  "Delete every entry of the directory at the native path DIRECTORY but the
ones named in the list KEEP.  A link is unlinked, never followed."
  (dolist (name (%posix-directory-names directory))
    (unless (member name keep :test #'equal)
      (let ((path (concatenate 'string directory "/" name)))
        (cond ((%posix-readlink path) (%posix-unlink path))
              ((%posix-directory-p path)
               (%delete-contents path)
               (%posix-rmdir path))
              (t (%posix-unlink path)))))))

(defun %delete-store-tree (directory)
  "Delete the directory at the pathname DIRECTORY and all in it, never
through a link: DIRECTORY itself may be one, and only the link goes then.
Returns false when nothing is there, and signals when what is there cannot
be read.  Trap: any path is deleted, so the caller checks it first
(GH #10009)."
  (let ((bare (%directory-namestring-bare directory)))
    (cond ((%posix-readlink bare) (%posix-unlink bare) t)
          ((%posix-directory-p bare)
           (%delete-contents bare)
           (%posix-rmdir bare)
           t)
          ((or (%posix-realpath bare) (probe-file directory))
           (error "~A cannot be read as a directory; not deleted." bare)))))

(defun %delete-replacement-directory (directory)
  "Delete DIRECTORY, its marker last, so that a kill part way leaves it
marked or debris.  Never through a link, nor while it holds a .dirty: a
store open there, or not closed."
  (when (%link-p directory)
    (error "~A is a link, which no replacement's directory is." directory))
  (let ((bare (%directory-namestring-bare directory)))
    (when (member ".dirty" (%posix-directory-names bare) :test #'string=)
      (error "~A holds a .dirty: a store open there, or not closed." bare))
    (%delete-contents bare (list +replacement-marker+))
    (when (member +replacement-marker+ (%posix-directory-names bare)
                  :test #'string=)
      (%posix-unlink (concatenate 'string bare "/" +replacement-marker+)))
    (%posix-rmdir bare)))

(define-condition store-replacement-cut-short (error)
  ((location :initarg :location :reader store-replacement-location)
   (replaced :initarg :replaced :reader store-replacement-replaced))
  (:report (lambda (condition stream)
             (format stream "A compaction of the store at ~A was cut short ~
and left ~A, and the location does not hold the replacement it made: move ~
what is at the location aside, or put ~:*~A back there, and open again."
                     (store-replacement-location condition)
                     (store-replacement-replaced condition))))
  (:documentation "Signalled by OPEN-GRAPH and MAKE-GRAPH, which delete
nothing then (GH #570)."))

(defun %clear-store-replacement (store new old)
  "Remove what a replacement of the STORE directory left beside and in it,
which is there.  Returns true when it found any.  Signals, and deletes
nothing, when the location holds what the replacement did not leave."
  (let ((found nil))
    (flet ((state (directory) (%replacement-state directory store))
           (exists (directory) (uiop:directory-exists-p directory)))
      (dolist (directory (list new old))
        (when (and (exists directory) (%replacement-debris-p directory))
          (%remove-replacement-debris directory)
          (setf found t)))
      (when (exists store)
        ;; The old store goes only when the location holds the replacement,
        ;; which carries its :COMPLETE marker until then.
        (when (and (state old) (eq (state store) :complete))
          ;; The renames are on disk before the old store goes.
          (%posix-fsync-directory
           (%directory-namestring-bare
            (uiop:pathname-parent-directory-pathname store)))
          (%delete-replacement-directory old)
          (setf found t))
        ;; A replacement that never took the location is abandoned.
        (when (and (state new) (not (exists old)))
          (%delete-replacement-directory new)
          (setf found t))
        ;; Only a marker naming this store: in a replacement being
        ;; built, which MAKE-GRAPH opens, it names the store replaced.
        (unless (or (exists new) (exists old))
          (let ((marker (merge-pathnames +replacement-marker+ store))
                (temp (merge-pathnames +replacement-marker-temp+ store)))
            (when (and (probe-file marker) (state store))
              (%delete-file marker)
              (setf found t))
            (when (and (probe-file temp) (not (probe-file marker)))
              (%delete-file temp)
              (setf found t))))))
    found))

(defun %finish-store-replacement (location &optional (clear-failed #'error))
  "Finish or undo a replacement of LOCATION's store that a crash cut short.
Returns :RESTORED when it put the replacement in the empty location, T when
it only cleared what was left, else NIL.  A failed restore signals; a
failure while clearing goes to CLEAR-FAILED, a function of the condition,
except STORE-REPLACEMENT-CUT-SHORT, which always signals."
  (let ((store (ignore-errors (%store-directory location))))
    (when (or (null store)
              (and *replacing-store*
                   (equal (namestring store) (namestring *replacing-store*))))
      (return-from %finish-store-replacement nil))
    (let ((new (%replacement-sibling store ".replacement"))
          (old (%replacement-sibling store ".replaced"))
          (restored nil)
          (put-back nil)
          (cleared nil))
      (when (and (not (uiop:directory-exists-p store))
                 (eq (%replacement-state new store) :complete))
        (%posix-rename (%directory-namestring-bare new)
                       (%directory-namestring-bare store))
        (setf restored t))
      ;; The location holds the replacement until the clear takes its
      ;; marker: MAKE-GRAPH must refuse it on a retry too.
      (setf put-back (eq (%replacement-state store store) :complete))
      ;; Before anything that can fail and warn: whether the location is
      ;; the replacement's to finish.
      (let ((old-claim (%replacement-claim old store))
            (new-claim (%replacement-claim new store)))
        (cond ((uiop:directory-exists-p store)
               (when (and old-claim (not (eq old-claim :unreadable))
                          (not (eq (%replacement-state store store)
                                   :complete)))
                 (error 'store-replacement-cut-short
                        :location store :replaced old)))
              ((or old-claim new-claim)
               (error 'store-replacement-cut-short
                      :location store :replaced (if old-claim old new)))))
      (block clear
        (handler-bind ((error
                         (lambda (condition)
                           (unless (typep condition
                                          'store-replacement-cut-short)
                             (funcall clear-failed condition)
                             (return-from clear)))))
          (setf cleared (%clear-store-replacement store new old))))
      (cond ((or restored put-back) :restored)
            (cleared t)))))

(defun %recover-store-replacement (location)
  "%FINISH-STORE-REPLACEMENT for OPEN-GRAPH and MAKE-GRAPH.  What it cannot
clear it logs and leaves for the next open, and the open goes on; a failed
restore and STORE-REPLACEMENT-CUT-SHORT stop it."
  (%finish-store-replacement
   location
   (lambda (condition)
     (log:warn "The replacement of the store at ~A was left as it is: ~A"
               location condition))))

(defun %replacement-leftover-p (location)
  "True when LOCATION is a directory a replacement of another store left:
it holds a marker naming that store, which no build here is making."
  (let ((store (ignore-errors (%store-directory location))))
    (when (and store (uiop:directory-exists-p store))
      (let ((file (merge-pathnames +replacement-marker+ store)))
        (when (probe-file file)
          (let ((name (ignore-errors
                       (with-open-file (in file)
                         (with-standard-io-syntax
                           (let ((*read-eval* nil))
                             (first (read in))))))))
            (and (not (equal name (%store-directory-name store)))
                 (not (and *replacing-store*
                           (equal name (%store-directory-name
                                        *replacing-store*)))))))))))

(defun %store-replacement-obstacles (location)
  "The directories beside LOCATION's store that a replacement would use and
that are there, but debris: someone else's, a link, or a replacement's the
open could not remove (it still holds the old store)."
  (let ((store (%store-directory location)))
    (loop for suffix in '(".replacement" ".replaced")
          for directory = (and store (%replacement-sibling store suffix))
          when (and directory
                    (or (%link-p directory)
                        (and (uiop:directory-exists-p directory)
                             (not (%replacement-debris-p directory)))))
            collect directory)))

(defun %replace-store (location build)
  "Replace the closed store at LOCATION with the one BUILD makes, called
with the directory to make it in.  Returns the store's directory.  Signals,
before it changes anything, when a directory it would use is someone
else's."
  (let* ((store (or (%store-directory location)
                    (error "~A names no directory to replace." location)))
         (new (%replacement-sibling store ".replacement"))
         (old (%replacement-sibling store ".replaced"))
         (built nil))
    (%finish-store-replacement store)
    (let ((obstacles (%store-replacement-obstacles store)))
      (when obstacles
        (error "~A is in the way of replacing the store at ~A."
               (first obstacles) store)))
    (ensure-directories-exist new)
    (%write-replacement-marker new store :building)
    (unwind-protect
         (let ((*replacing-store* store))
           (funcall build new)
           (setf built t))
      (unless built
        (ignore-errors (%delete-replacement-directory new))))
    (%write-replacement-marker new store :complete)
    (%write-replacement-marker store store :replaced)
    (%posix-rename (%directory-namestring-bare store)
                   (%directory-namestring-bare old))
    (%posix-rename (%directory-namestring-bare new)
                   (%directory-namestring-bare store))
    (%finish-store-replacement store)
    store))
