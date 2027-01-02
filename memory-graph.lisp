(in-package :graph-db)

;;;; In-memory storage backend for VivaceGraph (`memory-graph`).
;;;;
;;;; A general-purpose, explicitly-constructed in-memory graph: nodes are live
;;;; objects in a hash table (no mmap heap, no per-read deserialization), and the
;;;; adjacency indexes are in-RAM mirrors of the ve/vev/type-index shapes.
;;;; Durability is an image and the commit log a store on disk keeps (GH
;;;; #10079): docs/memory-graph-design.md, sections 13 and 14.
;;;;
;;;; This is Phase 2, Step 1 (see docs/memory-graph-design.md and GH #50): the
;;;; class + table skeleton + MAKE-MEMORY-GRAPH that constructs and closes
;;;; cleanly.  Node-ops, indexes, views and the spatial index arrive in the
;;;; following increments.
;;;;
;;;; Design decisions in force (Kevin, 2026-07-03):
;;;;   1. Dispatch by overriding the generic node-ops; the lhash/allocator/mmap
;;;;      path is left untouched.  MEMORY-GRAPH-MIXIN is the dispatch hook.
;;;;   2. Adjacency = in-RAM mirror of ve/vev/type-index (NOT edges on vertices).
;;;;   3. Durability = full journal: the commit log since GH #10079.
;;;;   4. Views + spatial are first-class, rebuilt in-RAM on open (v1).
;;;;   MVCC version chains are dropped on a memory-graph (single-writer, atomic
;;;;   node-swap, lock-free reads); the WITH-READ-SNAPSHOT API is kept.

;;; ---------------------------------------------------------------------------
;;; mem-table -- the in-RAM replacement for an LHASH vertex/edge table:
;;; id (16-byte uuid, EQUALP) -> live node object.  EQUALP keys are the
;;; portable choice across SBCL/CCL/ECL (uuid arrays compare by content), the
;;; same convention the algorithms projection uses.
;;; ---------------------------------------------------------------------------

(defstruct (mem-table (:constructor %make-mem-table) (:predicate mem-table-p))
  (data (make-hash-table :test 'equalp
                         #+sbcl :synchronized #+sbcl t
                         #+ccl :shared #+ccl t
                         #+lispworks :single-thread #+lispworks nil
                         #+graph-db-ecl-sync-hash :synchronized
                         #+graph-db-ecl-sync-hash t))
  ;; Writes are single-threaded (the transaction-manager lock serializes commit
  ;; apply), so this lock only guards the rare non-commit mutation; reads are
  ;; lock-free and see a whole node via atomic slot replacement.
  (lock (make-recursive-lock "mem-table"))
  ;; Back-references for lazy (fault-on-access) materialization: KIND (:vertex or
  ;; :edge) picks the node constructor, GRAPH gives the schema for type-id->class.
  ;; A lazy table's values are LZNODEs (parsed head + deferred data blob) until
  ;; first touch; see MEM-MATERIALIZE.  Both stay NIL for a non-lazy table.
  (kind nil)
  (graph nil))

(declaim (inline make-mem-table mem-table-get mem-table-put mem-table-rem))
(defun make-mem-table (&key kind graph) (%make-mem-table :kind kind :graph graph))

(defun mem-table-get (table key)
  "The node stored under KEY, or NIL."
  (values (gethash key (mem-table-data table))))

(defun mem-table-put (table key node)
  "Publish NODE under KEY (atomic slot replacement; lock-free readers see the
whole old or new node, never a torn one)."
  (setf (gethash key (mem-table-data table)) node))

(defun mem-table-rem (table key)
  (remhash key (mem-table-data table)))

(defun mem-table-count (table)
  (hash-table-count (mem-table-data table)))

(defmethod table-node-count ((table mem-table))   ; GRAPH-STATS, GH #642
  (mem-table-count table))

(defun map-mem-table (fn table &key collect-p)
  "Call FN on each node in TABLE.  With COLLECT-P, return the list of results."
  (let ((acc '()))
    (maphash (lambda (k v) (declare (ignore k))
               (let ((r (funcall fn v))) (when collect-p (push r acc))))
             (mem-table-data table))
    (when collect-p (nreverse acc))))

;;; ---------------------------------------------------------------------------
;;; Classes.  Backend (memory) and replication role are orthogonal axes, so the
;;; backend is a MIXIN: node-op methods specialize on MEMORY-GRAPH-MIXIN (more
;;; specific than the base GRAPH methods, so they win), while replication methods
;;; keep specializing on the role classes.
;;;   memory-graph        -- standalone, no replication
;;;   memory-peer-graph   -- in-memory device/hub peer (added when the peer path
;;;                          is wired; declared here so the lattice is explicit)
;;; ---------------------------------------------------------------------------

(defclass memory-graph-mixin ()
  ((lazy-p :initarg :lazy :accessor lazy-p :initform nil
           :documentation "When true, OPEN restores nodes as LZNODE blobs (parsed
head + deferred data) and materializes each live node only on first touch
(fault-on-access) -- open pays no MAKE-INSTANCE, which is ~85% of eager open cost
on ECL (#50).  Implies the VG-native image format (per-node blobs); the default
(NIL) keeps the eager cl-store path unchanged.")
   ;; What an open's replay starts above, and segments go by: the
   ;; spec's section 8 (GH #10079).
   (image-position :accessor image-position :initform 0
                   :documentation "The position of the image on the
disk: the highest id applied when it was written; 0 without one."))
  (:documentation "Storage-backend mixin marking a graph whose tables/indexes/
views live in RAM as live objects rather than in mmap'd files.  The node-op
generics dispatch on this class."))

(defclass memory-graph (memory-graph-mixin graph)
  ()
  (:documentation "A standalone in-memory graph (no replication)."))

;; The in-memory peer: memory storage backend x peer replication role.  The peer
;; transport (peer-sync / peer-writer-loop / peer-enqueue-write, in
;; graph-db/replication) dispatches on PEER-GRAPH, and every node mutation funnels
;; through the shared apply seam (apply-transaction / apply-tx-write), so the
;; memory apply methods (specialized on MEMORY-GRAPH-MIXIN) maintain the in-RAM
;; store for both pulled and locally-authored ops.  The peer's own durable state
;; (applied-op-ids lhash, lamport / field-stamps / conflict files) stays
;; file-backed, orthogonal to the in-RAM node storage.
(defclass memory-peer-graph (memory-graph-mixin peer-graph)
  ()
  (:documentation "An in-memory peer-graph (hub or device)."))

(defgeneric memory-graph-p (thing)
  (:method ((graph memory-graph-mixin)) graph)
  (:method (thing) (declare (ignore thing)) nil))

;;; ---------------------------------------------------------------------------
;;; Construction.  MAKE-MEMORY-GRAPH mirrors MAKE-GRAPH's wiring (schema,
;;; transaction-manager, journal, .dirty, registration) but builds in-RAM tables
;;; instead of mmap heap/lhash storage.  Indexes/views/spatial are wired in the
;;; following increments; for now their slots hold NIL, which CLOSE-GRAPH's
;;; type-guarded teardown tolerates.
;;; ---------------------------------------------------------------------------

(defun make-mem-spatial-index (&key (precision 7)
                                    (max-cells +spatial-insert-max-cells+)
                                    precision-counts)
  "A spatial-index whose skip-list slot is an in-RAM mem-skip-list, keyed by the
same composite (cell . node-id) as the on-disk index (duplicate-free).  Every
spatial op -- insert / remove / query-bbox / query-radius -- goes through
spatial-index-skip-list -> add-to-skip-list / make-range-cursor, which dispatch
to the mem list, so all of spatial-index.lisp (and the base
apply-tx-write-to-spatial-index maintenance) runs UNCHANGED on a memory-graph.
The composite key also removes the duplicate-key %mem-find overshoot that made
in-RAM REMOVE silently drop the wrong node.

COARSEST is seeded to PRECISION -- the SAME initial value MAKE-SPATIAL-INDEX /
OPEN-SPATIAL-INDEX give it -- so a memory index created at a non-default precision
starts its query clamp at the right level rather than one that is too fine.  A
structural image restore additionally passes the persisted PRECISION-COUNTS (the
histogram) and MAX-CELLS: COUNTS is replayed and COARSEST re-derived from it,
exactly as OPEN-SPATIAL-INDEX does on disk, so a coarsely-stored geometry stays
findable after a memory reopen instead of sorting past the clamped query range."
  (let ((idx (%make-spatial-index
              :skip-list (make-mem-skip-list :key-comparison 'reduce-comp-lessp
                                             :key-equal 'reduce-equal
                                             :value-equal 'equal :duplicates-allowed-p nil
                                             :head-key (list +min-sentinel+ +null-key+) :head-value nil
                                             :tail-key (list +max-sentinel+ +max-key+)  :tail-value nil)
              :heap nil :precision precision
              :max-cells max-cells :coarsest precision)))
    (when precision-counts
      (replace (spatial-index-precision-counts idx) precision-counts)
      (setf (spatial-index-coarsest idx)
            (or (loop for p from 1 to 12
                      when (plusp (aref (spatial-index-precision-counts idx) p))
                        return p)
                precision)))
    idx))

(defun %make-empty-memory-graph (name location &key (class 'memory-graph)
                                                 replication-key replication-port
                                                 lazy)
  "A fresh CLASS shell with empty in-RAM tables (no schema/txn wiring yet).
Shared by MAKE-MEMORY-GRAPH and OPEN-MEMORY-GRAPH; CLASS is MEMORY-GRAPH or
MEMORY-PEER-GRAPH.  With LAZY, the node tables materialize on first touch."
  (let ((graph (make-instance class
                              :graph-name name
                              :location location
                              :lazy lazy
                              :replication-key replication-key
                              :replication-port replication-port
                              :views
                              #+sbcl (make-hash-table :synchronized t)
                              #+ccl (make-hash-table :shared t)
                              #+lispworks (make-hash-table :single-thread nil)
                              #+ecl (make-hash-table #+graph-db-ecl-sync-hash :synchronized
                                                      #+graph-db-ecl-sync-hash t)
                              :cache (make-id-table :synchronized t :weakness :value)
                              :vertex-table (make-mem-table)
                              :edge-table (make-mem-table)
                              :heap nil
                              :indexes nil
                              :ve-index-in (make-mem-ve-index)
                              :ve-index-out (make-mem-ve-index)
                              :vev-index (make-mem-vev-index)
                              :vertex-index (make-mem-type-index)
                              :edge-index (make-mem-type-index)
                              ;; Spatial indexes are created LAZILY, per
                              ;; (owner-class . slot), by %SPATIAL-INDEX-FOR --
                              ;; which dispatches through MAKE-GRAPH-SPATIAL-INDEX
                              ;; to MAKE-MEM-SPATIAL-INDEX here.  Nothing to wire
                              ;; up at construction.
                              )))
    ;; Wire the node tables back to the graph + their kind, so lazy materialization
    ;; (MEM-MATERIALIZE) is self-contained (needs the schema + the right ctor).
    (setf (mem-table-kind (vertex-table graph)) :vertex
          (mem-table-graph (vertex-table graph)) graph
          (mem-table-kind (edge-table graph)) :edge
          (mem-table-graph (edge-table graph)) graph)
    graph))

(defun %write-dirty-marker (path)
  (%write-marker path))

(defun %abort-memory-graph-open (graph dirty-preexisted)
  "Best-effort teardown for a MAKE-MEMORY-GRAPH/OPEN-MEMORY-GRAPH
aborted partway (GH #230) -- the memory analogue of %ABORT-GRAPH-OPEN.
Once GRAPH-OPEN-P is set the graph is fully wired, so the normal
CLOSE-GRAPH path (checkpoint skipped) does the whole job; before that,
close what a partial open can hold: the replication-log stream, a
peer's applied-op-ids lhash, restored vector segments, and the
*GRAPHS*/open-store registrations.  No open step mutates the durable
record (the journal is replayed into RAM, never rewritten), so the disk
side's MUTATED gate reduces to marker ownership: delete .dirty only
when THIS call wrote it fresh (DIRTY-PREEXISTED nil) -- a pre-existing
marker records an earlier crash this abort must not erase.  That rule
governs only the pre-OPEN-P branch: past OPEN-P, CLOSE-GRAPH removes
the marker regardless of provenance, which is harmless here -- a
memory open never gates on it and always replays the journal.  Returns
NIL; never signals."
  (handler-case
      (if (graph-open-p graph)
          (let ((*graph* graph))
            (close-graph graph :snapshot-p nil))
          (progn
            (ignore-errors (stop-replication graph))
            (ignore-errors
              (maphash (lambda (k seg)
                         (declare (ignore k))
                         (ignore-errors (close-vector-segment seg)))
                       (vector-segments graph)))
            (ignore-errors
              (when (eq graph (gethash (graph-name graph) *graphs*))
                (remhash (graph-name graph) *graphs*)))
            (ignore-errors (%unregister-open-store graph))
            (ignore-errors
              (when (slot-boundp graph 'transaction-manager)
                (close-replication-log graph)))
            (ignore-errors (close-store-log graph))
            (ignore-errors
              (when (and (slot-exists-p graph 'applied-op-ids)
                         (slot-boundp graph 'applied-op-ids)
                         (lhash-p (applied-op-ids graph)))
                (close-lhash (applied-op-ids graph))))
            (ignore-errors (close-peer-logs graph))
            ;; Flushed first; a flush that fails leaves it (GH #10118).
            (ignore-errors
              (unless dirty-preexisted
                (%take-marker-away (location graph))))))
    (serious-condition () nil))
  nil)

(defun %validate-peer-role (peer-role origin-id)
  (when (and peer-role (not (member peer-role '(:hub :device))))
    (error ":PEER-ROLE must be :HUB or :DEVICE, got ~S" peer-role))
  (when (and (eq peer-role :device) (null origin-id))
    (error "a :DEVICE memory-peer-graph requires a hub-minted :ORIGIN-ID")))

(defun %init-memory-peer-slots (graph mode path peer-role origin-id peer-host
                                export-predicate device-registry merge-policy
                                reference-classes peer-schema-version)
  "Populate a memory-peer-graph's peer slots, mirroring MAKE-GRAPH/OPEN-GRAPH's
peer branch.  The peer state is file/lhash-backed (orthogonal to the in-RAM node
store): the durable Lamport clock, per-field stamps, conflict records, and the
applied-op-id dedup lhash (opened when MODE is :OPEN and it already exists)."
  (setf (peer-role graph) peer-role
        (origin-id graph) origin-id
        (peer-host graph) peer-host
        (export-predicate graph) export-predicate
        (merge-policy graph) merge-policy
        (device-registry graph) device-registry
        (reference-classes graph) reference-classes
        (peer-schema-version graph) peer-schema-version
        (lamport-counter graph) (load-lamport-counter graph)
        (field-stamps graph) (load-field-stamps graph)
        (node-origins graph) (load-node-origins graph)   ; #6 :ORIGIN partitions
        (peer-conflicts graph) (load-peer-conflicts graph)
        (peer-rejections graph) (load-peer-rejections graph)
        (applied-op-ids graph)
        (let ((loc (format nil "~A/applied-ops/" path)))
          (if (and (eq mode :open) (probe-file (format nil "~Astruct.dat" loc)))
              (open-lhash loc)
              (make-lhash :location loc :buckets 8))))
  (when (eq mode :open)
    (peer-observe-rejections graph)))

(defun make-memory-graph (name location
                          &key package replication-port replication-key
                            peer-role origin-id peer-host lazy
                            export-predicate device-registry merge-policy
                            reference-classes (peer-schema-version '(1 0))
                            (system-clock *system-clock*)
                            (durability :flushed)
                            (log-keep-size :default))
  "Create a brand-new in-memory graph named NAME.  LOCATION is used for the
commit log, the image and the schema (the RAM structures are rebuilt from
them on OPEN-MEMORY-GRAPH).  With :PEER-ROLE (:HUB or :DEVICE, a :DEVICE also
needs a hub-minted :ORIGIN-ID) a MEMORY-PEER-GRAPH is built and the peer
replication path is wired.  With :LAZY, the graph uses the VG-native image format
and materializes nodes on first touch (fault-on-access) for a near-instant open.
:SYSTEM-CLOCK (default *SYSTEM-CLOCK*) attaches the graph to the image-level
epoch clock, exactly as MAKE-GRAPH does (GH #176).  :DURABILITY is the
level of its commits, as MAKE-GRAPH's (GH #10079), and :LOG-KEEP-SIZE
what a hub keeps of its log (GH #10080).
Registers the graph and returns it."
  (%validate-peer-role peer-role origin-id)
  (check-durability durability)
  (check-log-keep-size log-keep-size)
  ;; A slashless namestring keeps LOCATION a FILE pathname, so every
  ;; MERGE-PATHNAMES sidecar (tx/, applied-ops/, ...) lands in the
  ;; store's PARENT directory.  Normalize once, before any use
  ;; (GH #222/#230).
  (setq location (namestring (%directory-pathname location)))
  ;; A .dirty under LOCATION means a live holder or a crashed store, and
  ;; CREATING over either silently orphans its journal and image.  Refuse
  ;; before any side effect, as MAKE-GRAPH does (GH #246, #250).  Only
  ;; OPEN-MEMORY-GRAPH supersedes the marker: an open always rebuilds
  ;; from the durable journal, so there an unclean shutdown is recovered.
  (when (probe-file (format nil "~A.dirty" location))
    (error 'store-not-closed-cleanly-error
           :location location :found (store-stop-kind location)))
  (%refuse-a-store-at location)               ; a closed store (GH #587)
  (ensure-directories-exist location)
  (let* ((path (pathname location))
         (graph (%make-empty-memory-graph
                 name path
                 :class (if peer-role 'memory-peer-graph 'memory-graph)
                 :lazy lazy
                 :replication-key replication-key
                 :replication-port replication-port))
         (done nil))
    ;; GH #230: MAKE-GRAPH's abort-guard shape -- a failure below must
    ;; not leak streams or leave a half-registered graph behind.
    (unwind-protect
        (progn
          (let ((*graph* graph))
            (init-schema graph)
            ;; Before the schema's file is written (GH #10118).
            (%write-dirty-marker path)
            (update-schema graph)
            (setf (gethash name *graphs*) graph)
            (%register-open-store graph))
          (when peer-role
            (%init-memory-peer-slots graph :make path peer-role origin-id
                                     peer-host export-predicate
                                     device-registry merge-policy
                                     reference-classes peer-schema-version))
          (setf (transaction-manager graph)
                (make-instance 'transaction-manager :graph graph)
                (graph-durability graph) durability)
          (note-log-keep-size graph log-keep-size)
          (ensure-directories-exist
           (persistent-transaction-directory graph))
          (init-replication-log graph)
          (open-store-log graph)
          (setf (graph-open-p graph) t)
          ;; As MAKE-GRAPH and OPEN-MEMORY-GRAPH do: register this
          ;; graph's DEF-UNIQUE constraints so an ABSENT index means
          ;; "not built yet" rather than "brand new" (GH #129).  No
          ;; nodes yet, so no scan.
          (let ((*graph* graph))
            (install-unique-tuple-constraints graph))
          ;; Join the image-level clock (GH #176) BEFORE replication
          ;; starts (GH #238): an inbound push must never mint ids from
          ;; the pre-attach counter, and a failed attach then has no
          ;; replication threads to tear down.  GRAPH-OPEN-P is already
          ;; set, so the abort guard unwinds a failure from here on
          ;; through the NORMAL close path (same intent as GH #212).
          (when system-clock
            (attach-to-system-clock graph system-clock))
          ;; A store killed before its first checkpoint has an image to
          ;; be refused by (GH #10080).
          (unless (files-engine-p graph)
            (%write-memory-checkpoint graph))
          (start-replication graph :package package)
          (setf done t)
          graph)
      (unless done
        ;; The marker is always ours here: a pre-existing one was
        ;; refused above (GH #250).
        (%abort-memory-graph-open graph nil)
        (%remove-made-store-files location)))))

;;; ---------------------------------------------------------------------------
;;; Durability: an image (graph.img), written at a checkpoint and at a
;;; clean close, and the commit log, whose records above the image's
;;; position an open applies.  docs/commit-steps.md has the steps of a
;;; commit, an open and a checkpoint; docs/memory-graph-design.md,
;;; section 14, what differs from a store on disk.  The image is local:
;;; cl-store is not portable across Lisp implementations.
;;; ---------------------------------------------------------------------------

;; Of a store made under *COMMITS-TO-FILES-P* alone, since GH #10079.
(defmethod retain-committed-transaction-p ((graph memory-graph-mixin))
  (declare (ignore graph))
  t)

;;; Its journal is the commit log, read from the image's position on
;;; (GH #10079; the spec's section 8; docs/tla/Commit.tla).

(defmethod replay-floor ((graph memory-graph-mixin))
  (image-position graph))

(defmethod log-retire-mark ((graph memory-graph-mixin) &key closing)
  (declare (ignore closing))
  (image-position graph))

(defmethod open-store-log ((graph memory-graph-mixin))
  "No heap says that a memory graph keeps a log: its class does."
  (let ((directory (persistent-transaction-directory graph))
        (keeps-p (uses-commit-log-p graph)))
    (when keeps-p
      (ensure-directories-exist directory)
      (when (journals-own-feed-p graph)
        (note-commit-log-feed directory)))
    (when (or keeps-p
              (and (probe-file directory) (%segment-files directory)))
      (%open-log-in graph directory))))

(defmethod recovery-transaction-files ((graph memory-graph-mixin))
  "An older engine's .txn files above the image's position: one at or
below it is in the image, and may be older than a record (GH #10027)."
  (remove-if (lambda (file)
               (<= (transaction-file-id file) (image-position graph)))
             (call-next-method)))

(defun memory-image-file (location)
  (format nil "~A/graph.img" location))

;;; Derived-structure persistence (#50, downstream-app perf): rebuilding the
;;; derived structures on open -- above all the aggregate (reduce) VIEWS --
;;; dominates on-device open cost (~23 s for that app's rollups, every open). So
;;; the image pickles them too, as FLAT dumps (no mem struct with its rw-lock /
;;; function refs goes on the wire), and open restores them STRUCTURALLY -- direct
;;; skip-list / index inserts, no map / reduce / geohash recompute.

(defvar *memory-image-view-dump* :none
  "Bound during OPEN-MEMORY-GRAPH to the image's per-view entry dumps (or :NONE
for a v1 / absent image), so RESTORE-VIEWS repopulates the view skip-lists
structurally instead of regenerating them.")

;; Unique constraints (#6): the dump/load helpers live in unique-constraint.lisp
;; (loaded after this file); forward-declared so the image codec here compiles clean.
;; The "was it loaded?" flag is defined HERE because OPEN-MEMORY-GRAPH binds it.
(declaim (ftype (function (t) t) %dump-unique-indexes rebuild-unique-indexes
                                 rebuild-secondary-indexes
                                 install-secondary-indexes
                                 install-unique-tuple-constraints
                                 install-unique-slot-constraints)
         (ftype (function (t t) t) %load-unique-indexes))
(defvar *memory-image-unique-loaded* nil
  "Bound NIL by OPEN-MEMORY-GRAPH; set T by the image restore when the unique-index
dump was loaded, so OPEN skips the fresh-graph / crash REBUILD-UNIQUE-INDEXES.")

(defun %dump-mem-index (data-ht)
  "Flat (key . id-list) dump of a mem-*-index's DATA hashtable."
  (let ((acc '()))
    (maphash (lambda (k il)
               (let ((ids '()))
                 (maphash (lambda (id v) (declare (ignore v)) (push id ids))
                          (mem-index-list-ids il))
                 (push (cons k ids) acc)))
             data-ht)
    acc))

(defun %load-mem-index (data-ht dump)
  (dolist (pair dump)
    (let ((il (make-mem-index-list)))
      (dolist (id (cdr pair)) (mem-index-list-add il id))
      (setf (gethash (car pair) data-ht) il))))

(defun %dump-mem-skip-list (sl)
  "In-order (key . value) dump of a mem-skip-list (the spatial grid, a view)."
  (let ((c (make-cursor sl)) (acc '()))
    (loop for node = (cursor-next c :eoc) until (eq node :eoc)
          do (push (cons (%sn-key node) (%sn-value node)) acc))
    (nreverse acc)))

(defun %load-mem-skip-list (sl entries)
  (dolist (e entries) (add-to-skip-list sl (car e) (cdr e))))

(defun %dump-views (graph)
  "Per-view (class-name view-name entries) for every mem-backed view."
  (let ((acc '()))
    (maphash (lambda (class-name view-group)
               (maphash (lambda (view-name view)
                          (when (mem-skip-list-p (view-skip-list view))
                            (push (list class-name view-name
                                        (%dump-mem-skip-list (view-skip-list view)))
                                  acc)))
                        (view-group-table view-group)))
             (views graph))
    acc))

;;; Per-(owner . slot) spatial-index image records (shared by both image formats).
;;; Each record is (OWNER SLOT PAIRS PRECISION MAX-CELLS COUNTS): the flat
;;; (cell . node-id)->NIL skip-list dump plus everything OPEN-SPATIAL-INDEX needs to
;;; recreate the index without touching a node -- its grid precision, insert cap and
;;; precision histogram.  Restoring these directly is what lets a memory graph reopen
;;; its spatial indexes structurally (no node scan), and on a LAZY graph without
;;; materializing the nodes that would have been scanned.

(defun %dump-mem-spatial-indexes (graph)
  "One image record per (owner . slot) spatial index GRAPH holds."
  (let ((dumps '()))
    (maphash (lambda (key idx)
               (push (list (car key) (cdr key)
                           (%dump-mem-skip-list (spatial-index-skip-list idx))
                           (spatial-index-precision idx)
                           (spatial-index-max-cells idx)
                           (copy-seq (spatial-index-precision-counts idx)))
                     dumps))
             (spatial-indexes graph))
    dumps))

(defun %restore-mem-spatial-index (graph owner slot pairs precision max-cells counts)
  "Recreate GRAPH's (OWNER . SLOT) spatial index STRUCTURALLY from an image record:
a fresh mem index at the persisted PRECISION / MAX-CELLS / histogram COUNTS, its
cells loaded straight from PAIRS -- no node scan, no geohash recompute."
  (let ((idx (make-mem-spatial-index :precision precision
                                     :max-cells max-cells
                                     :precision-counts counts)))
    (%load-mem-skip-list (spatial-index-skip-list idx) pairs)
    (setf (gethash (cons owner slot) (spatial-indexes graph)) idx)
    idx))

;;; ===========================================================================
;;; VG-native image format + fault-on-access (lazy) materialization.
;;;
;;; WHY a second format: on ECL, restoring the image is ~85% MAKE-INSTANCE cost
;;; (building the live CLOS nodes), ~15% deserialize, ~0.5% byte-parse -- so the
;;; wire format is NOT the lever (a cl-store->native swap is a wash).  The lever is
;;; NOT building the nodes you don't touch.  cl-store can't do that (it inlines a
;;; whole instance per node); the native format stores each node as a compact
;;; record -- head fields packed raw + the SAME data blob VG's on-disk heap writes
;;; ((serialize (data node))) -- so open can stop at the blob (an LZNODE) and defer
;;; MAKE-INSTANCE to first touch.  SERIALIZE-MULTIPLE is O(k^2) per call, so every
;;; SERIALIZE here is on ONE small object (a node's data alist / one key / value),
;;; never the aggregate.
;;; ===========================================================================

;;; ---- write: growable little-endian byte buffer ----
(define-condition memory-image-type-id-too-wide (error)
  ((type-id :initarg :type-id :reader mitw-type-id)
   (nbytes  :initarg :nbytes  :reader mitw-nbytes))
  (:report
   (lambda (c s)
     (format s "type-id ~D does not fit the ~D-byte field this memory-image ~
version uses.  Refusing rather than truncating (GH #187)."
             (mitw-type-id c) (mitw-nbytes c)))))

(defun ni-type-id (buf type-id nbytes)
  "Write TYPE-ID as NBYTES.  NI-UINT truncates via LDB, which is how #187 --
a type-id of 70000 restored as 4464 -- stayed invisible; refuse instead."
  (unless (< type-id (ash 1 (* 8 nbytes)))
    (error 'memory-image-type-id-too-wide :type-id type-id :nbytes nbytes))
  (ni-uint buf type-id nbytes))

(defun ni-mkbuf () (make-array 65536 :element-type '(unsigned-byte 8)
                               :adjustable t :fill-pointer 0))
(declaim (inline ni-u8 ni-uint ni-bytes ni-blob ni-lisp))
(defun ni-u8 (buf b) (vector-push-extend b buf))
(defun ni-uint (buf n nbytes)
  (dotimes (i nbytes) (vector-push-extend (ldb (byte 8 (* i 8)) n) buf)))
(defun ni-bytes (buf vec)
  (let ((n (length vec))) (dotimes (i n) (vector-push-extend (aref vec i) buf))))
(defun ni-blob (buf vec) (ni-uint buf (length vec) 4) (ni-bytes buf vec))
(defun ni-lisp (buf val) (ni-blob buf (serialize val)))

;;; ---- read: cursor over a byte array ----
(defstruct (ric (:constructor ni-ric (bytes))) bytes (i 0 :type fixnum))
(declaim (inline ri-u8 ri-uint ri-bytes ri-blob ri-lisp))
(defun ri-u8 (rc) (prog1 (aref (ric-bytes rc) (ric-i rc)) (incf (ric-i rc))))
(defun ri-uint (rc nbytes)
  (let ((n 0) (i (ric-i rc)) (b (ric-bytes rc)))
    (dotimes (k nbytes) (setf n (dpb (aref b (+ i k)) (byte 8 (* k 8)) n)))
    (setf (ric-i rc) (+ i nbytes)) n))
(defun ri-bytes (rc n)
  (let* ((i (ric-i rc)) (v (subseq (ric-bytes rc) i (+ i n))))
    (setf (ric-i rc) (+ i n)) v))
(defun ri-blob (rc) (ri-bytes rc (ri-uint rc 4)))
(defun ri-lisp (rc) (deserialize (ri-blob rc)))

;;; ---- LZNODE: a not-yet-materialized node.  Parsed head (cheap; ~0.5% of open)
;;; + the deferred data blob.  Deliberately NOT a node instance -- MAKE-INSTANCE is
;;; the ~85% cost we defer to first touch (MEM-MATERIALIZE).  A lazy mem-table's
;;; values are LZNODEs until touched, then swapped for the live node.
(defstruct (lznode (:constructor make-lznode) (:predicate lznode-p))
  (type-id 0) (deleted-p nil) (revision 0) (commit-epoch 0)
  from to (weight 1.0) (data-blob nil))

;;; node record = raw head fields + length-prefixed data blob (edges add from/to/
;;; weight before data).  Writer handles a live node OR an LZNODE (untouched nodes
;;; pass their blob straight through -- no re-serialize on checkpoint).
(defun ni-node (buf id x edge-p &optional (w +image-type-id-bytes+))
  (if (lznode-p x)
      (progn
        (ni-type-id buf (lznode-type-id x) w) (ni-blob buf id)
        (ni-u8 buf (if (lznode-deleted-p x) 1 0))
        (ni-uint buf (lznode-revision x) 4) (ni-uint buf (lznode-commit-epoch x) 8)
        (when edge-p (ni-blob buf (lznode-from x)) (ni-blob buf (lznode-to x))
              (ni-lisp buf (lznode-weight x)))
        (ni-blob buf (lznode-data-blob x)))
      (progn
        (ni-type-id buf (type-id x) w) (ni-blob buf id)
        (ni-u8 buf (if (deleted-p x) 1 0))
        (ni-uint buf (revision x) 4) (ni-uint buf (commit-epoch x) 8)
        (when edge-p (ni-blob buf (from x)) (ni-blob buf (to x)) (ni-lisp buf (weight x)))
        (ni-blob buf (serialize (data x))))))

(defun ri-node (rc edge-p &optional (w +image-type-id-bytes+))
  "Read one record into (values ID LZNODE) -- head parsed, data blob deferred."
  (let* ((type-id (ri-uint rc w)) (id (ri-blob rc)) (del (= 1 (ri-u8 rc)))
         (rev (ri-uint rc 4)) (ce (ri-uint rc 8))
         (from (when edge-p (ri-blob rc))) (to (when edge-p (ri-blob rc)))
         (weight (if edge-p (ri-lisp rc) 1.0))
         (blob (ri-blob rc)))
    (values id (make-lznode :type-id type-id :deleted-p del :revision rev
                            :commit-epoch ce :from from :to to :weight weight
                            :data-blob blob))))

;;; ---- materialize: LZNODE -> live node (the deferred MAKE-INSTANCE + deserialize)
(defun %lznode->node (table id lz)
  (let* ((graph (mem-table-graph table))
         (edge-p (eq (mem-table-kind table) :edge))
         (type-id (lznode-type-id lz))
         (class (node-type-name
                 (lookup-node-type-by-id type-id (if edge-p :edge :vertex) :graph graph)))
         (blob (lznode-data-blob lz))
         (data (when blob (deserialize blob)))
         (node
          (if edge-p
              (%make-edge :id id :type-id type-id :revision (lznode-revision lz)
                          :commit-epoch (lznode-commit-epoch lz) :deleted-p (lznode-deleted-p lz)
                          :from (lznode-from lz) :to (lznode-to lz) :weight (lznode-weight lz)
                          :data data :bytes blob :written-p t :data-pointer 0 :class class)
              (%make-vertex :id id :type-id type-id :revision (lznode-revision lz)
                            :commit-epoch (lznode-commit-epoch lz) :deleted-p (lznode-deleted-p lz)
                            :data data :bytes blob :written-p t :data-pointer 0 :class class))))
    ;; Fault-in builds the node from a blob; stamp it here (GH #53).
    (setf (node-graph node) graph)
    node))

(defun mem-materialize (table id lz)
  "Build the live node from LZ and atomically swap it into TABLE under ID (so later
lookups return the live object).  Returns the node."
  (let ((node (%lznode->node table id lz)))
    (mem-table-put table id node)
    node))

;;; ---- derived-structure sections (id-based; identical whether lazy or eager) ----
(defun ni-index (buf dump keyfn)     ; dump = list of (key . id-list)
  (ni-uint buf (length dump) 4)
  (dolist (pair dump)
    (funcall keyfn buf (car pair))
    (let ((ids (cdr pair)))
      (ni-uint buf (length ids) 4)
      (dolist (id ids) (ni-blob buf id)))))
(defun ri-index (rc keyrd)
  (let ((n (ri-uint rc 4)) (acc '()))
    (dotimes (i n)
      (let ((key (funcall keyrd rc)) (m (ri-uint rc 4)) (ids '()))
        (dotimes (j m) (push (ri-blob rc) ids))
        (push (cons key (nreverse ids)) acc)))
    (nreverse acc)))
(defun ni-key-type (buf k &optional (w +image-type-id-bytes+))
  (ni-type-id buf k w))
(defun ri-key-type (rc &optional (w +image-type-id-bytes+)) (ri-uint rc w))
(defun ni-key-ve (buf k &optional (w +image-type-id-bytes+))
  (ni-blob buf (ve-key-id k)) (ni-type-id buf (ve-key-type-id k) w))
(defun ri-key-ve (rc &optional (w +image-type-id-bytes+))
  (let ((id (ri-blob rc)) (ti (ri-uint rc w)))
    (make-ve-key :id id :type-id ti)))
(defun ni-key-vev (buf k &optional (w +image-type-id-bytes+))
  (ni-blob buf (vev-key-out-id k)) (ni-blob buf (vev-key-in-id k))
  (ni-type-id buf (vev-key-type-id k) w))
(defun ri-key-vev (rc &optional (w +image-type-id-bytes+))
  (let ((o (ri-blob rc)) (in (ri-blob rc)) (ti (ri-uint rc w)))
    (make-vev-key :out-id o :in-id in :type-id ti)))
;; Tagged value codec for spatial values / view keys: VG's SERIALIZE cannot
;; round-trip a bare (unsigned-byte 8) array (ids/uuids -- the on-disk path always
;; handles those as raw bytes), and view keys are composite lists that CONTAIN id
;; arrays.  So encode byte arrays as raw blobs (tag 1), lists element-wise (tag 2),
;; and everything else via SERIALIZE (tag 3).
(defun ni-val (buf v)
  (cond
    ((typep v '(array (unsigned-byte 8) (*))) (ni-u8 buf 1) (ni-blob buf v))
    ((and (consp v) (null (cdr (last v))))    (ni-u8 buf 2) (ni-uint buf (length v) 4)
                                              (dolist (e v) (ni-val buf e)))
    ((null v)                                 (ni-u8 buf 2) (ni-uint buf 0 4))
    (t                                        (ni-u8 buf 3) (ni-blob buf (serialize v)))))
(defun ri-val (rc)
  (ecase (ri-u8 rc)
    (1 (ri-blob rc))
    (2 (let ((n (ri-uint rc 4))) (loop repeat n collect (ri-val rc))))
    (3 (deserialize (ri-blob rc)))))

(defun ni-pairs (buf dump)           ; skip-list dump = list of (key . value)
  (ni-uint buf (length dump) 4)
  (dolist (p dump) (ni-val buf (car p)) (ni-val buf (cdr p))))
(defun ri-pairs (rc)
  (let ((n (ri-uint rc 4)) (acc '()))
    (dotimes (i n) (push (cons (ri-val rc) (ri-val rc)) acc))
    (nreverse acc)))
(defun ni-views (buf graph)
  (let ((dump (%dump-views graph)))
    (ni-uint buf (length dump) 4)
    (dolist (vd dump)
      (destructuring-bind (class-name view-name entries) vd
        (ni-lisp buf class-name) (ni-lisp buf view-name) (ni-pairs buf entries)))))
(defun ri-views (rc)
  (let ((n (ri-uint rc 4)) (acc '()))
    (dotimes (i n) (push (list (ri-lisp rc) (ri-lisp rc) (ri-pairs rc)) acc))
    (nreverse acc)))

(defparameter *native-image-magic* #(86 71 77 73)) ; "VGMI"

(defun %image-version (file)
  "The version in the head of the image FILE: the four octets after the
native format's four.  NIL for a file that does not begin with those: the
cl-store image of an engine before GH #10080."
  (with-open-file (s file :element-type '(unsigned-byte 8))
    (and (>= (file-length s) 8)
         (loop for b across *native-image-magic*
               always (eql b (read-byte s)))
         (loop for i below 4 sum (ash (read-byte s) (* 8 i))))))

(defun image-stamped-p (file)
  "True when the image FILE is one that an engine before the commit log
refuses: versions 10 and 11 (the spec's section 17)."
  (and (probe-file file)
       (member (%image-version file)
               (list +native-image-version+ +store-image-version+))
       t))

;;; ---- spatial: per-(owner . slot) index records ----
;;;
;;; The image carries one record per (owner . slot) index (%DUMP-MEM-SPATIAL-INDEXES),
;;; each with its own cells, precision, insert cap and histogram, so restore loads the
;;; skip-lists DIRECTLY -- no node scan, and on a LAZY graph no materialization.  This
;;; is what removed the old rebuild-from-nodes pass (and its %MEM-LZNODE-MAY-BE-
;;; SPATIAL-P over-approximation, which faulted in every node of any class with any
;;; :INDEX slot).  Only the cl-store v1 (nodes-only) fallback still rebuilds, through
;;; %REBUILD-DERIVED-FROM-NODES, which is why this declaim stays.

;; spatial-registry.lisp loads after this file.
(declaim (ftype (function (t t t) t) %spatial-index-for))

(defun ni-spatial (buf graph)
  "Write GRAPH's per-(owner . slot) spatial index records into the native buffer."
  (let ((recs (%dump-mem-spatial-indexes graph)))
    (ni-uint buf (length recs) 4)
    (dolist (rec recs)
      (destructuring-bind (owner slot pairs precision max-cells counts) rec
        (ni-lisp buf owner) (ni-lisp buf slot)
        (ni-uint buf precision 2) (ni-uint buf max-cells 4)
        (dotimes (p 13) (ni-uint buf (aref counts p) 4))
        (ni-pairs buf pairs)))))

(defun ri-spatial (rc)
  "Read the per-(owner . slot) spatial records back into a list of
 (OWNER SLOT PAIRS PRECISION MAX-CELLS COUNTS)."
  (let ((n (ri-uint rc 4)) (acc '()))
    (dotimes (i n)
      (let* ((owner (ri-lisp rc)) (slot (ri-lisp rc))
             (precision (ri-uint rc 2)) (max-cells (ri-uint rc 4))
             (counts (make-array 13 :element-type 'fixnum :initial-element 0)))
        (dotimes (p 13) (setf (aref counts p) (ri-uint rc 4)))
        (push (list owner slot (ri-pairs rc) precision max-cells counts) acc)))
    (nreverse acc)))

(defun write-memory-image-native (graph file)
  "Write to FILE GRAPH's full state in the VG-native format: per-node blob
records plus the same structural derived dumps.  Untouched LZNODEs pass
their blob through.  Version 10; 9, the same layout, for a store that a
test made as an engine before the commit log would have."
  (let ((buf (ni-mkbuf)))
    ;; v4 added :unique; v5 = composite-key spatial pairs; v6 = one spatial record
    ;; per (owner . slot), each with its own precision/cap/histogram.  v7 is
    ;; v6's LAYOUT exactly (the pair codec always round-tripped values); it
    ;; bumps because a spatial entry's value now carries its type tag, and a v6
    ;; image's NIL values would restore an index no scoped query can filter on
    ;; (GH #104).  v8 is v7's layout with type-id widened 2 -> 4 bytes (#187);
    ;; v9 is v8's layout and bumps because a node is now indexed under every
    ;; geometry slot (#60): a v8 spatial section is incomplete.  v5-v8 are
    ;; still read, so an older image is never orphaned.  v10 is v9's
    ;; layout, and is what an engine before the log refuses (GH #10080).
    (ni-bytes buf *native-image-magic*)
    (ni-uint buf (if (files-engine-p graph) 9 +native-image-version+) 4)
    (ni-uint buf (load-highest-transaction-id graph) 8)
    (let ((vt (mem-table-data (vertex-table graph)))
          (et (mem-table-data (edge-table graph))))
      (ni-uint buf (hash-table-count vt) 4)
      (maphash (lambda (id x) (ni-node buf id x nil)) vt)
      (ni-uint buf (hash-table-count et) 4)
      (maphash (lambda (id x) (ni-node buf id x t)) et))
    (ni-index buf (%dump-mem-index (mem-type-index-data (vertex-index graph))) #'ni-key-type)
    (ni-index buf (%dump-mem-index (mem-type-index-data (edge-index graph)))   #'ni-key-type)
    (ni-index buf (%dump-mem-index (mem-ve-index-data (ve-index-in graph)))    #'ni-key-ve)
    (ni-index buf (%dump-mem-index (mem-ve-index-data (ve-index-out graph)))   #'ni-key-ve)
    (ni-index buf (%dump-mem-index (mem-vev-index-data (vev-index graph)))     #'ni-key-vev)
    ;; Spatial: one record per (owner . slot), so restore reloads the skip-lists
    ;; directly -- no rebuild-from-nodes, no lazy materialization.
    (ni-spatial buf graph)
    (ni-views buf graph)
    (ni-val buf (%dump-unique-indexes graph))   ; unique constraints (#6)
    (with-open-file (s file :direction :output
                       :element-type '(unsigned-byte 8) :if-exists :supersede
                       :if-does-not-exist :create)
      (write-sequence buf s))))

(defun %signal-unsupported-memory-image-version (ver file)
  "The image is the ONLY durable copy of a cleanly-closed memory graph -- the
journal is cleared on checkpoint (GH #65) -- so the old advice to delete it and
recover from the journal was actively wrong (it discards the graph and 'succeeds'
onto an empty one).  Say what remedies actually exist instead."
  (error "Unsupported memory-image format v~D at ~A (this build reads v5, v6, ~
v7, v8, v9, v10 and v11, writing v10 and v11).  This image is the ONLY ~
durable record of a cleanly-closed memory graph -- the commit log's ~
segments that it holds are retired after every checkpoint, so deleting ~
the image discards the graph, ~
it does not recover it.  Open it with a build that reads v~D."
         ver file ver))

(defun %custom-node-geometry-classes ()
  "The classes carrying an application-supplied NODE-GEOMETRY method -- i.e. every
method specializer other than the engine's own T and NODE defaults.  Such a node
has a geometry that no slot declaration reveals, so it cannot be skipped when
deciding whether an LZNODE is worth materializing during a v5 spatial migration
(GH #65)."
  (let ((defaults (list (find-class t) (find-class 'node))))
    (loop for m in (generic-function-methods #'node-geometry)
          for spec = (first (method-specializers m))
          ;; TYPEP guard: an EQL specializer is not a type specifier, so it must
          ;; never reach the SUBTYPEP test below.
          when (and (typep spec 'class) (not (member spec defaults)))
            collect spec)))

(defun %mem-lznode-may-be-spatial-p (graph lz edge-p custom-classes)
  "True when the class of the unmaterialized LZ could carry a geometry, so it is
worth the MAKE-INSTANCE cost while migrating a v5 image's spatial index (GH #65)."
  (let* ((meta (ignore-errors
                (lookup-node-type-by-id (lznode-type-id lz)
                                        (if edge-p :edge :vertex) :graph graph)))
         (class (and meta (find-class (node-type-name meta) nil))))
    (and class
         (or (node-geometry-index-slots class)
             (some (lambda (c) (subtypep class c)) custom-classes))
         t)))

(declaim (ftype (function () t) %forget-spatial-class-memos))
;; NOTINLINE: a test counts the rebuilds by swapping it (CLAUDE.md traps).
(declaim (notinline %rebuild-memory-spatial-indexes-from-nodes))
(defun %rebuild-memory-spatial-indexes-from-nodes (graph)
  "Rebuild GRAPH's per-(owner . slot) spatial indexes by visiting every node --
the v5 migration path (GH #65).  v5's writer emitted its spatial section EMPTY
BY DESIGN (see WRITE-MEMORY-IMAGE-NATIVE's v5 comment in history) -- restore was
always meant to rederive it from the nodes, so this is not a lossy compromise,
it is what v5 specified.  Recovers the logic 714eb3b deleted (pre-per-(owner .
slot) registry) and re-targets it at today's registry.

Lazy-safe -- and this is why it serves BOTH lazy and non-lazy graphs, not just a
non-lazy fallback: an LZNODE is materialized ONLY when its class could carry a
geometry (NODE-GEOMETRY-INDEX-SLOTS, or a class a NODE-GEOMETRY method
specializes on), so a graph with one geometry-bearing class among many touches
only that fraction -- fault-on-access survives for everything else."
  (%forget-spatial-class-memos)         ; #60: re-derive the method owners too
  (clrhash (spatial-indexes graph))            ; in-RAM indexes own no heap storage
  (let ((*graph* graph)                        ; node reads must resolve in GRAPH
        (customs (%custom-node-geometry-classes))
        (count 0))
    (dolist (edge-p (list nil t) count)
      (let ((table (if edge-p (edge-table graph) (vertex-table graph)))
            (entries '()))
        (when table
          (maphash (lambda (id x) (push (cons id x) entries))
                   (mem-table-data table))
          (dolist (e entries)
            (let* ((raw (cdr e))
                   (node (if (lznode-p raw)
                             (when (%mem-lznode-may-be-spatial-p graph raw edge-p customs)
                               (mem-materialize table (car e) raw))
                             raw)))
              (when (and node (not (deleted-p node)))
                ;; One insert per geometry (#60).
                (loop for ((owner . slot) . geom) in (%node-spatial-keys node)
                      do (spatial-index-insert
                          (%spatial-index-for graph owner slot)
                          (id node) geom (%node-spatial-type-tag node))
                         (incf count))))))))))

(defun %install-memory-spatial-indexes (graph)
  "The memory backend's INSTALL-SPATIAL-INDEXES (GH #66): when a restored
spatial index's persisted precision differs from the one its slot option
declares, or a declared one the image lacks has stored nodes (GH #602),
re-grid through the lazy-aware rebuild of GH #65, which materializes only
the geometry-bearing classes' nodes.  The rebuild
re-creates every index at its declared precision, so one stale index
costs the whole spatial rebuild; until #66 a memory index reopened at
its persisted precision and over-covered at the old grid."
  (let ((stale (%stale-spatial-indexes graph))
        (missing (%missing-spatial-indexes graph)))
    (when stale
      (dolist (s stale)
        (destructuring-bind (owner slot was now) s
          (log:info "Memory spatial index ~S.~S declares precision ~D but ~
                     was written at ~D; rebuilding the spatial indexes."
                    owner slot now was))))
    ;; A spatial index declared since the image was written, over nodes
    ;; already stored, is built with the rest (GH #602).
    (when (or stale missing)
      (%rebuild-memory-spatial-indexes-from-nodes graph)
      (%create-missing-spatial-indexes graph missing))))

(defun restore-memory-image-native (graph file)
  "Restore a VG-native image, v5 through v10.  When GRAPH is LAZY, node tables
receive LZNODE blobs (no MAKE-INSTANCE -- fault-on-access); otherwise each
node is materialized now.  The ve/vev/type indexes and the views are restored
STRUCTURALLY either way.  v6's per-(owner . slot) spatial records are also
restored structurally; v5 (whose spatial section is one flat, always-empty
(cell . node-id) pair list -- empty BY DESIGN, not truncated) has that section
discarded and its spatial index rebuilt from the just-restored nodes instead
(GH #65), via %REBUILD-MEMORY-SPATIAL-INDEXES-FROM-NODES -- lazy-safe, so this
runs on a LAZY graph too (the Android field device's config, and the case #65
was filed for).  Returns :STRUCTURAL and stashes the view dump in
*MEMORY-IMAGE-VIEW-DUMP*."
  (let* ((bytes (with-open-file (s file :element-type '(unsigned-byte 8))
                  (let ((a (make-array (file-length s) :element-type '(unsigned-byte 8))))
                    (read-sequence a s) a)))
         (rc (ni-ric bytes))
         (lazy (lazy-p graph))
         (vtable (vertex-table graph))
         (etable (edge-table graph))
         (ver nil))
    (ri-bytes rc 4)                                ; magic
    (setf ver (ri-uint rc 4))                       ; format version
    ;; A format bump is usually a mid-stream layout change that cannot be read
    ;; positionally by a parser expecting a different one, so anything but the
    ;; known versions is rejected loudly rather than misparsed (GH #65).  v6 made
    ;; the spatial section per-(owner . slot); v7 shares v6's layout exactly
    ;; and differs only in what a spatial entry's value holds (GH #104).  Both
    ;; v5 and v6 are migrated below.
    (unless (member ver '(5 6 7 8 9 10))
      (%signal-unsupported-memory-image-version ver file))
    (setf (image-position graph) (ri-uint rc 8))    ; highest-tx-id
    ;; v8 widened type-id 2 -> 4 bytes (#187).  Every record and index key
    ;; before it is parsed POSITIONALLY, so the width has to be selected per
    ;; version and threaded through -- reading a v7 image at 4 bytes shifts
    ;; every field after the type-id.
    (let ((w (if (< ver 8) 2 +image-type-id-bytes+)))
      (let ((nv (ri-uint rc 4)))
        (dotimes (i nv)
          (multiple-value-bind (id lz) (ri-node rc nil w)
            (mem-table-put vtable id
                           (if lazy lz (%lznode->node vtable id lz))))))
      (let ((ne (ri-uint rc 4)))
        (dotimes (i ne)
          (multiple-value-bind (id lz) (ri-node rc t w)
            (mem-table-put etable id
                           (if lazy lz (%lznode->node etable id lz))))))
      (flet ((rd-type (rc) (ri-key-type rc w))
             (rd-ve   (rc) (ri-key-ve rc w))
             (rd-vev  (rc) (ri-key-vev rc w)))
        (%load-mem-index (mem-type-index-data (vertex-index graph))
                         (ri-index rc #'rd-type))
        (%load-mem-index (mem-type-index-data (edge-index graph))
                         (ri-index rc #'rd-type))
        (%load-mem-index (mem-ve-index-data (ve-index-in graph))
                         (ri-index rc #'rd-ve))
        (%load-mem-index (mem-ve-index-data (ve-index-out graph))
                         (ri-index rc #'rd-ve))
        (%load-mem-index (mem-vev-index-data (vev-index graph))
                         (ri-index rc #'rd-vev))))
    (if (= ver 5)
        (ri-pairs rc)         ; v5's flat spatial pairs: always empty, discard (GH #65)
        (dolist (rec (ri-spatial rc))
          (destructuring-bind (owner slot pairs precision max-cells counts) rec
            (%restore-mem-spatial-index graph owner slot pairs precision max-cells counts))))
    (setf *memory-image-view-dump* (or (ri-views rc) '()))
    ;; unique constraints (#6): both v5 and v6 always write the section -- guard on
    ;; remaining bytes anyway, harmlessly, so a truncated tail cannot signal here.
    (when (< (ric-i rc) (length (ric-bytes rc)))
      (%load-unique-indexes graph (ri-val rc)))
    ;; Pre-v9 migration: rederive the spatial index from the nodes.  v5 never
    ;; carried one (GH #65); v6 carried one whose entries have no type tag, and
    ;; the rebuild is the only way to write them -- a re-insert over an existing
    ;; (cell . node-id) is a duplicate-key no-op and would leave the tag NIL
    ;; (GH #104); v7 and v8 carry one index per class where a node now belongs
    ;; in one per geometry slot (#60).  %REBUILD-MEMORY-SPATIAL-INDEXES-FROM-
    ;; NODES clears the registry first, so the restored indexes are dropped,
    ;; not merged into.  Lazy-safe (see its docstring), so this runs on a LAZY
    ;; graph too.
    (when (< ver 9) (%rebuild-memory-spatial-indexes-from-nodes graph))
    :structural))

(defun %call-writing-memory-image (graph writer)
  "Replace GRAPH's image file by what WRITER writes to the path it is
given.  The old one, which may be the only full copy of the graph, stays
until the new one is whole and on disk; an error leaves it (GH #10036)."
  (let* ((file (memory-image-file (location graph)))
         (tmp (format nil "~A.tmp" file))
         (written-p nil))
    (unwind-protect
         (progn
           (funcall writer tmp)
           ;; A string would be taken for a native name.
           (%posix-fsync-file (pathname tmp))
           (%rename-file tmp file)
           (setf written-p t))
      (unless written-p
        (ignore-errors (%delete-file tmp))))
    ;; The caller deletes the log next: the rename must be on disk first.
    (%posix-fsync-directory (location graph))))

(defun write-memory-image (graph)
  "Persist GRAPH's full in-RAM state -- node tables AND every derived structure
(ve/vev/type indexes, spatial grid, view ordered-maps) -- to its image file in one
write.  A LAZY graph uses the VG-native format (per-node blobs, so open can defer
materialization); otherwise the cl-store v2 format.  Persisting the derived
structures (vs rebuilding on open) is what keeps OPEN-MEMORY-GRAPH fast."
  (%call-writing-memory-image
   graph
   (if (lazy-p graph)
       (lambda (file) (write-memory-image-native graph file))
       (lambda (file) (%write-memory-image-cl-store graph file)))))

(defun %store-with-image-head (object file)
  "CL-STORE:STORE OBJECT in FILE behind the native format's four octets
and +STORE-IMAGE-VERSION+ in four more."
  (with-open-file (out file :direction :output :if-exists :supersede
                            :if-does-not-exist :create
                            :element-type '(unsigned-byte 8))
    (write-sequence *native-image-magic* out)
    (dotimes (i 4)
      (write-byte (ldb (byte 8 (* 8 i)) +store-image-version+) out))
    (cl-store:store object out)))

(defun %write-memory-image-cl-store (graph file)
  "Write GRAPH's full state to FILE in the cl-store format, behind a
head that an engine before the commit log refuses (GH #10080); without
one for a store that a test made as such an engine would have."
  (funcall
   (if (files-engine-p graph) #'cl-store:store #'%store-with-image-head)
   ;; v4: per-(owner . slot) spatial records (v3 wrote :spatial NIL).  v5 is
   ;; v4's shape with a type tag on each spatial entry (GH #104); v6 is
   ;; v5's shape with every geometry slot indexed (#60).
   (list :version 6
         :highest-tx-id (load-highest-transaction-id graph)
         :vertices (map-mem-table #'identity (vertex-table graph) :collect-p t)
         :edges (map-mem-table #'identity (edge-table graph) :collect-p t)
         :type-vertex (%dump-mem-index
                       (mem-type-index-data (vertex-index graph)))
         :type-edge   (%dump-mem-index (mem-type-index-data (edge-index graph)))
         :ve-in       (%dump-mem-index (mem-ve-index-data (ve-index-in graph)))
         :ve-out      (%dump-mem-index (mem-ve-index-data (ve-index-out graph)))
         :vev         (%dump-mem-index (mem-vev-index-data (vev-index graph)))
         ;; One record per (owner-class . slot) index: cells + precision + cap +
         ;; histogram, so restore recreates each index directly (no node scan).
         :spatial     (%dump-mem-spatial-indexes graph)
         :views       (%dump-views graph)
         :unique      (%dump-unique-indexes graph))   ; #6
   file))

(defun %rebuild-derived-from-nodes (graph vertices edges)
  "v1 fallback: rebuild indexes + spatial from the restored nodes (idempotent;
mem-index-list is a set, deleted nodes stay indexed and scans filter them)."
  (let ((*graph* graph))
    (dolist (v vertices) (add-node-to-indexes v graph :unless-present t))
    (dolist (e edges)     (add-node-to-indexes e graph :unless-present t))
    (flet ((reindex (n)
             (unless (deleted-p n)
               (loop for ((owner . slot) . geom) in (%node-spatial-keys n)
                     do (spatial-index-insert
                         (%spatial-index-for graph owner slot)
                         (id n) geom (%node-spatial-type-tag n))))))
      (dolist (v vertices) (reindex v))
      (dolist (e edges)    (reindex e)))))

(defun %restore-node-image (file)
  "CL-STORE:RESTORE FILE with *INITIALIZING-NODE* bound.  A checkpoint image's
node objects have their persistent slots reconstructed via (SETF
SLOT-VALUE-USING-CLASS), outside any transaction -- materialization from
durable bytes, not user mutation, which is what *INITIALIZING-NODE* exists
for (GH #135).  The single implementation of that escape: also called by
tests/multi-graph-tests.lisp, which restores a raw image directly to inspect
its shape."
  (let ((*initializing-node* t))
    (if (%image-version file)
        ;; Past the head that an engine before the log refuses.
        (with-open-file (in file :element-type '(unsigned-byte 8))
          (file-position in 8)
          (cl-store:restore in))
        (cl-store:restore file))))

(defun restore-memory-image (graph)
  "Populate GRAPH's mem-tables -- and, for a current-version image, its derived
structures -- from its cl-store image if one exists (the schema must already be
restored so the node classes are defined).  Returns :STRUCTURAL when the image
restored the indexes/spatial/views directly (no rebuild), :REBUILT when an
older (pre-v5) image was rebuilt from the nodes, or NIL when no image was
present.  The per-view dump is stashed in *MEMORY-IMAGE-VIEW-DUMP* for
RESTORE-VIEWS."
  (setf *memory-image-view-dump* :none)
  (let ((file (memory-image-file (location graph))))
    (when (probe-file file)
      ;; A cl-store image, with its head or without one, or a native
      ;; one, which also refuses a version it does not know.
      (unless (member (%image-version file)
                      (list nil +store-image-version+))
        (return-from restore-memory-image
          (restore-memory-image-native graph file)))
      (destructuring-bind (&key version highest-tx-id vertices edges
                                type-vertex type-edge ve-in ve-out vev spatial views
                                unique
                           &allow-other-keys)
          (%restore-node-image file)
        (setf (image-position graph) (or highest-tx-id 0))
        ;; The image never carries a node's graph, so stamp on the way in --
        ;; the rebuild below uses these nodes before any lookup (GH #53).
        (dolist (v vertices)
          (setf (node-graph v) graph)
          (mem-table-put (vertex-table graph) (id v) v))
        (dolist (e edges)
          (setf (node-graph e) graph)
          (mem-table-put (edge-table graph) (id e) e))
        (cond
          ((and (member version '(5 6)) type-vertex)
           ;; Structural restore -- direct index/skip-list inserts, no map/reduce/
           ;; geohash recompute.  This is what keeps open fast (#50).  An older image
           ;; (v4's entries carry no type tag, GH #104; v3 wrote :SPATIAL NIL;
           ;; v2 keyed cells by bare string) fails the version check and falls
           ;; through to the rebuild-from-nodes branch below.  v5's spatial
           ;; section names one index per class (#60): it is re-derived from
           ;; the nodes below instead of restored.
           (%load-mem-index (mem-type-index-data (vertex-index graph)) type-vertex)
           (%load-mem-index (mem-type-index-data (edge-index graph))   type-edge)
           (%load-mem-index (mem-ve-index-data (ve-index-in graph))    ve-in)
           (%load-mem-index (mem-ve-index-data (ve-index-out graph))   ve-out)
           (%load-mem-index (mem-vev-index-data (vev-index graph))     vev)
           ;; Spatial: one record per (owner . slot), recreated structurally from its
           ;; own cells, precision, cap and histogram -- no rebuild from the nodes.
           (if (eql version 5)
               (%rebuild-memory-spatial-indexes-from-nodes graph)
               (dolist (rec spatial)
                 (destructuring-bind (owner slot pairs precision max-cells
                                      counts)
                     rec
                   (%restore-mem-spatial-index graph owner slot pairs precision
                                               max-cells counts))))
           (setf *memory-image-view-dump* (or views '()))
           (when unique (%load-unique-indexes graph unique))   ; #6
           :structural)
          (t
           (%rebuild-derived-from-nodes graph vertices edges)
           :rebuilt))))))

(declaim (notinline %delete-journal-file))
(defun %delete-journal-file (file)
  (%delete-file file))

;; Tests swap it; ECL would compile a same-file call directly.
(declaim (notinline clear-memory-journal))

(defun clear-memory-journal (graph)
  "Delete every .txn file an older engine left (after an image checkpoint),
oldest first and up to one that stays.  What a kill or a failure leaves is
then the newest ones in a row: an older one left without its successors
would be replayed over the image (GH #10027, #10037)."
  (dolist (f (transaction-files graph))
    (handler-case (%delete-journal-file f)
      (error (c)
        (log:warn "~A cannot be deleted yet: ~A" f c)
        ;; One marked as applied is not replayed.  One that cannot be
        ;; read either may be.
        (unless (ignore-errors (transaction-file-flagged-p f))
          (return))))))

;; Tests swap it with (SETF FDEFINITION).
(declaim (notinline write-memory-image))

(defun %retire-imaged-segments (graph log)
  "Go on in a new segment of GRAPH's LOG and let go of the ones before it
whose records its image holds, as far as RETIRE-LOG may: not past a
reader, nor past what a device has yet to push.  When nothing may go,
no segment is begun.  A segment that cannot be made is logged: the
records stay, an open leaves them out, and the next append makes the
segment first."
  (when (with-recursive-lock-held ((log-readers-lock graph))
          (log-retire-floor graph))
    (handler-case (holding-off-interrupts
                    (commit-log-begin-segment log)
                    (retire-log graph))
      (log-append-error (c)
        (log:warn "The commit log in ~A keeps what its image holds: ~A"
                  (commit-log-directory log) c)))))

(defun %write-memory-checkpoint (graph &key opening)
  "Write GRAPH's image and let go of what it holds, with the manager lock:
a commit meanwhile would be in neither, a pulled write would lose its
marker (GH #573).  In this order: the log is flushed; the image, with
the highest id applied as its position; a device's pull-pending marker,
unless this is an open's (OPENING); an older engine's .txn files; and
the segments before a new one that RETIRE-LOG lets go of (GH #10079,
#10080; the spec's sections 8 and 17).  Signals
STORE-NOT-ACCEPTING-ERROR for a store that has stopped.

The gate is closed first, and then the manager's lock taken: the files
beside the image are copied to checkpoints/<position>/ once the image
is written, and several of their writers hold no manager lock
(%CHECKPOINT-SIDE-FILES, GH #10119).  From inside a write of the same
store, or under its manager's lock, signals
CHECKPOINT-INSIDE-WRITE-ERROR."
  ;; Before the lock: another checkpoint may hold it and wait for this
  ;; thread.
  (when (inside-store-write-p graph)
    (error 'checkpoint-inside-write-error))
  (with-recursive-lock-held ((checkpoint-lock graph))
    (with-store-gate-closed ((graph-gate graph))
      (with-transaction-manager-lock ((transaction-manager graph))
        ;; Part of a commit may be in its tables.
        (check-store-not-stopped graph)
        (let ((log (commit-log graph))
              ;; The id the image is given: nothing is applied meanwhile.
              (position (load-highest-transaction-id graph)))
          ;; Or the image holds a commit that a power loss takes from the
          ;; log (docs/tla/README.md, "SealImage").
          (when log
            (commit-log-flush log))
          ;; The files beside the image first: a cut before the image
          ;; leaves them ahead of it, as a kill leaves them at any
          ;; time, and the open's replay stands that.  The other order
          ;; left an image ahead of them, with ops whose stamps and ids
          ;; were in no file (GH #10120, decision 7).  A device's copy
          ;; then holds its pull-pending marker, which its restore
          ;; puts down in any case (GH #10121).
          (%checkpoint-side-files graph position)
          (%checkpoint-step :memory-image)
          (write-memory-image graph)
          (setf (image-position graph) position)
          ;; Not an open's: what a kill took of a pull is not in this
          ;; image, and START-REPLICATION has yet to see the marker
          ;; (GH #573, #10080).  Before the log lets go of anything.
          (when (and (peer-graph-p graph) (eq (peer-role graph) :device)
                     (not opening))
            (clear-peer-pull-pending graph))
          (clear-memory-journal graph)
          (when log
            (%retire-imaged-segments graph log)))))))

(defun checkpoint-memory-graph (graph)
  "Persist GRAPH's current in-RAM state to its image now, then let go of the
log's segments it holds -- the same checkpoint CLOSE-GRAPH does, but callable
at any time.  A store that has stopped signals STORE-NOT-ACCEPTING-ERROR:
its next open applies its log over the last image (GH #10079).

IMPORTANT for a peer DEVICE: pulled state is applied directly (APPLY-PEER-CREATE-
WRITES) and is NOT journaled, so between opens it is durable ONLY through this
image.  Call CHECKPOINT-MEMORY-GRAPH after a PEER-SYNC so the pulled subgraph
survives a restart (or an unclean shutdown) without having to re-sync --
otherwise the next OPEN-MEMORY-GRAPH restores the last image, and the next
PEER-SYNC is a full resync (GH #573).  Cheap: ~0.06 s / 0.2 MB for ~800 nodes."
  (check-type graph memory-graph-mixin)
  (%write-memory-checkpoint graph)
  graph)

(defmethod checkpoint-graph ((graph memory-graph-mixin))
  "CHECKPOINT-MEMORY-GRAPH.  => the image's position, which is also
the id of the checkpoint of the files beside it."
  (checkpoint-memory-graph graph)
  (image-position graph))

(defun %open-memory-graph-1 (graph name path schema-file
                             &key package peer-role origin-id peer-host
                               regenerate-views export-predicate
                               device-registry merge-policy reference-classes
                               peer-schema-version system-clock
                               (durability :flushed)
                               (log-keep-size :default))
  "Private body of OPEN-MEMORY-GRAPH (GH #230): every step that opens a
stream, registers GRAPH, or starts a thread runs here, inside the
caller's abort guard.  Returns GRAPH."
  (let ((*graph* graph) (*memory-image-view-dump* :none)
        (*memory-image-unique-loaded* nil))
    (if (probe-file schema-file)
        (progn
          (setf (schema graph) (cl-store:restore schema-file))
          (restore-schema-locks (schema graph)))
        (init-schema graph))
    (setf (schema-lock (schema graph)) (make-recursive-lock))
    ;; Before the schema's file is written.  One that is there stays
    ;; as it is until the open is done (GH #10118).
    (unless (probe-file (%marker-path path))
      (%write-dirty-marker path))
    (update-schema graph)
    (setf (gethash name *graphs*) graph)
    (%register-open-store graph)
    ;; A peer's state, before the replay, as in OPEN-GRAPH (GH #555).
    (when peer-role
      (%init-memory-peer-slots graph :open path peer-role origin-id peer-host
                               export-predicate device-registry merge-policy
                               reference-classes peer-schema-version))
    ;; Restore the checkpoint, then replay the journal tail committed after it.
    ;; Recovery runs BEFORE the transaction-manager is installed (the reaper
    ;; tolerates the unbound slot); the retain hook keeps the journal.
    (let ((image-restore-result (restore-memory-image graph)))
      (setf (graph-durability graph) durability)
      (note-log-keep-size graph log-keep-size)
      ;; The next id is drawn above the mark, which a power loss can
      ;; leave below the image (docs/tla/README.md, "PastImage").
      (persist-highest-transaction-id (image-position graph) graph)
      ;; Vector segments (GH #58): reopen-or-rebuild BEFORE any journal
      ;; replay, mirroring OPEN-GRAPH.  RECOVER-TRANSACTIONS replays through
      ;; the shared APPLY-TRANSACTION, which maintains segments via
      ;; %ENSURE-SEGMENT -- and an unregistered (owner . slot) there
      ;; unconditionally CREATE-VECTOR-SEGMENTs over any same-named file
      ;; already on disk, destroying it.  RESTORE-MEMORY-IMAGE above has
      ;; already populated the type index (structurally, or via the v1
      ;; rebuild-from-nodes fallback) for either branch below, so a rebuild
      ;; here sweeps the right checkpoint-time corpus; replay then updates
      ;; the segment(s) incrementally, same story as the spatial index.
      ;; Skipped on a LAZY graph, same reason RESTORE-SECONDARY-INDEXES is
      ;; skipped below: a rebuild sweep would materialize every LZNODE blob.
      (unless (lazy-p graph)
        (restore-vector-segments graph))
      ;; As OPEN-GRAPH: the checkpoint's id, before the log is opened.
      (setf (graph-checkpoint-id graph) (%sweep-checkpoints path))
      (open-store-log graph)
      (check-replay-role graph)
      (flet ((replay ()
               ;; An older engine's .txn files first: they are older
               ;; than any record.
               (let ((*replay-segment-rebuilds* '()))
                 (recover-transactions graph)
                 (let ((replayed (replay-commit-log graph)))
                   (when *replay-count-cell*
                     (setf (car *replay-count-cell*) replayed)))
                 (rebuild-mismatched-segments graph))
               (if (uses-commit-log-p graph)
                   (retire-log-at-open graph)
                   (close-store-log graph))))
        (if (eq image-restore-result :structural)
            ;; v2 image: views/indexes/spatial were restored structurally.
            ;; Create + populate the views from the image dump, THEN replay
            ;; the journal tail so its authored ops update the
            ;; already-restored derived structures incrementally (fast open
            ;; -- no map/reduce regen; #50).
            (progn (restore-views graph)
                   (replay))
            ;; v1 / no image: load the journal tail into the tables first,
            ;; then rebuild views in-RAM from ALL restored nodes
            ;; (rebuild-on-open fallback).
            (progn (replay)
                   (restore-views graph)))))
    ;; As OPEN-GRAPH after a kill (store-gate.lisp, GH #10120).
    (settle-unlogged-count path)
    ;; A changed :SPATIAL-PRECISION declaration re-grids its index here, as
    ;; INSTALL-SPATIAL-INDEXES does on disk; after the journal replay so the
    ;; rebuild sees every node (GH #66).
    (%install-memory-spatial-indexes graph)
    ;; Reconcile the declarative view registry (issue #49) after views are
    ;; restored AND the journal tail is replayed, so any regenerate sees all
    ;; nodes.
    (install-views graph)
    (when regenerate-views
      (regenerate-all-views graph))
    ;; Unique constraints (issue #6): the image restore (structural or
    ;; cl-store) loads the unique indexes -- so scan-rebuild only when it did
    ;; NOT (a fresh graph, or a pre-#6 v3 image / crash fallback).  This is
    ;; the durable path on the memory backend: no open-time scan, no
    ;; lazy-node materialization.
    (unless *memory-image-unique-loaded*
      (rebuild-unique-indexes graph))
    ;; DEF-UNIQUE constraints the image did not carry (one declared while the
    ;; graph was closed).  Deliberately NOT lazy-guarded, unlike the ordered
    ;; indexes below: a missing constraint silently stops ENFORCING, so the
    ;; scan is worth the materialization -- the same trade REBUILD-UNIQUE-
    ;; INDEXES above already makes.  A normal reopen restores every constraint
    ;; from the image, so this is a no-op there.  Scans per owner type, so an
    ;; unrelated class's blobs stay unmaterialized either way (GH #107).
    ;; A :UNIQUE slot the image lacks, likewise (GH #599).
    (install-unique-slot-constraints graph)
    (install-unique-tuple-constraints graph)
    ;; General ordered indexes: rebuild-on-open on the memory backend (image
    ;; persistence is a follow-up, mirroring unique's v1).  REBUILD covers the
    ;; MOP :INDEX slots; INSTALL covers DEF-INDEX declarations.  NOT on a LAZY
    ;; graph: rebuilding scans every node and would thus MATERIALIZE the
    ;; LZNODE blobs, defeating fault-on-access (a geometry :INDEX slot alone
    ;; would trip it).  A lazy graph maintains its indexes in-session via
    ;; APPLY; persisting them in the checkpoint image (so a lazy reopen needs
    ;; no scan) is the deferred follow-up.
    ;; Counting indexes (GH #361) ride the same trade: no sidecar on this
    ;; backend, so they are rebuilt from the nodes here and every declared
    ;; one installed.  A LAZY graph builds none, and every count query
    ;; answers the declared-but-unbuilt 0 0 (spec §2.4).  That contract
    ;; is enforced in REBUILD-COUNT-INDEXES itself, which is a
    ;; flag-clearing no-op on a lazy graph: CLOSE-GRAPH's stale rebuild
    ;; reaches it from outside this guard (GH #361).
    (unless (lazy-p graph)
      (rebuild-secondary-indexes graph)
      (install-secondary-indexes graph)
      (rebuild-count-indexes graph)
      (install-count-indexes graph)))
  (setf (transaction-manager graph)
        (make-instance 'transaction-manager :graph graph))
  (ensure-directories-exist (persistent-transaction-directory graph))
  (init-replication-log graph)
  (setf (graph-open-p graph) t)
  ;; Join the image-level clock (GH #176) BEFORE replication starts
  ;; (GH #238), with GRAPH-OPEN-P already set -- see MAKE-MEMORY-GRAPH's
  ;; comment.
  (when system-clock
    (attach-to-system-clock graph system-clock))
  ;; The first open of an older engine's store, or of one without an
  ;; image: one that such an engine refuses is written, once (GH #10080).
  (unless (or (files-engine-p graph)
              (image-stamped-p (memory-image-file (location graph))))
    (%write-memory-checkpoint graph :opening t))
  (start-replication graph :package package)
  graph)

(defun open-memory-graph (name location
                          &key package replication-port replication-key
                            peer-role origin-id peer-host lazy regenerate-views
                            export-predicate device-registry merge-policy
                            reference-classes (peer-schema-version '(1 0))
                            (system-clock *system-clock*)
                            (durability :flushed)
                            (log-keep-size :default))
  "Reopen the in-memory graph NAME from LOCATION: restore the schema, restore the
image checkpoint (if any), then apply the commit log above it.  Tolerates a
.dirty marker (a memory-graph always rebuilds from its image and its log, so
an unclean shutdown is recovered, not an error).  :PEER-ROLE and the peer keys
mirror MAKE-MEMORY-GRAPH, reopening a MEMORY-PEER-GRAPH.  With :LAZY, nodes restore
as deferred blobs and materialize on first touch (needs a VG-native image).
:SYSTEM-CLOCK (default *SYSTEM-CLOCK*) attaches to the image-level epoch clock,
as OPEN-GRAPH does (GH #176)."
  (%validate-peer-role peer-role origin-id)
  (check-durability durability)
  (check-log-keep-size log-keep-size)
  ;; Normalize a slashless LOCATION before any use, as MAKE-MEMORY-GRAPH
  ;; does (GH #222/#230).
  (setq location (namestring (%directory-pathname location)))
  (ensure-directories-exist location)
  (let* (;; The image is written whole and is trusted; the files beside
         ;; it are put back from checkpoints/ where they are not, before
         ;; one of them is read.  This open never asked for a word to
         ;; recover (store-restore.lisp; GH #10120, decision 12).
         (restored (or (restore-at-open location t
                                        :device-p (eq peer-role :device)
                                        :except '("graph.img"))
                       (%read-restored-note location)))
         (*replay-count-cell* (and restored (list 0)))
         (path (pathname location))
         (schema-file (format nil "~A/schema.dat" location))
         (dirty-preexisted (probe-file (format nil "~A.dirty" location)))
         (graph (%make-empty-memory-graph
                 name path
                 :class (if peer-role 'memory-peer-graph 'memory-graph)
                 :lazy lazy
                 :replication-key replication-key
                 :replication-port replication-port))
         (done nil))
    ;; What a device pulled since the checkpoint is gone (GH #10121).
    (when (and restored
               (or (eq peer-role :device) (%device-store-p location)))
      (%mark-device-restored location))
    ;; The image and the log are flushed; the schema, a peer's files
    ;; and the segments are not, and no checkpoint holds them yet
    ;; (GH #10118; the checkpoint design, section 16, point 4).
    (when (and dirty-preexisted
               (eq :power-loss (store-stop-kind location)))
      (warn 'files-not-trusted-warning :location location
                                       :found :power-loss))
    ;; GH #230: abort guard, as in MAKE-MEMORY-GRAPH.
    (unwind-protect
        (prog1
            (%open-memory-graph-1 graph name path schema-file
                                  :package package
                                  :peer-role peer-role
                                  :origin-id origin-id
                                  :peer-host peer-host
                                  :regenerate-views regenerate-views
                                  :export-predicate export-predicate
                                  :device-registry device-registry
                                  :merge-policy merge-policy
                                  :reference-classes reference-classes
                                  :peer-schema-version peer-schema-version
                                  :system-clock system-clock
                                  :durability durability
                                  :log-keep-size log-keep-size)
          ;; Recovered: the marker found becomes this open's own.
          (when dirty-preexisted
            (%write-dirty-marker path))
          (setf done t)
          (when restored
            (%clear-restored-note location)
            (warn 'store-restored-warning
                  :location location :checkpoint restored
                  :replayed (car *replay-count-cell*))))
      (unless done
        (%abort-memory-graph-open graph dirty-preexisted)))))

;; Clean-close checkpoint.  Runs BEFORE the base CLOSE-GRAPH removes .dirty
;; and nils the tables.  With :SNAPSHOT-P NIL, for a store that has
;; stopped, and when the log cannot be flushed, there is none: the log
;; keeps what is above the last image, and the next open applies it (GH
;; #10079; the spec's section 8).  Nor on Windows while another program
;; holds the old image (GH #10107).  Any other error of the image fails the
;; close.
(defmethod close-graph :before ((graph memory-graph-mixin) &key (snapshot-p t))
  (when (and (graph-open-p graph) snapshot-p)
    (handler-case (%write-memory-checkpoint graph)
      (store-not-accepting-error ()
        (log:warn "~A has stopped: its close writes no image"
                  (graph-name graph)))
      (commit-not-durable (c)
        (log:warn "~A closes without an image: ~A" (graph-name graph) c))
      #+win32
      (win32-error (c)
        (unless (eql +error-sharing-violation+ (win32-error-code c))
          (error c))
        (log:warn "~A closes without an image: ~A" (graph-name graph) c)))))

;;; ---------------------------------------------------------------------------
;;; Step 2 -- node-op overrides for the mem-table path.
;;;
;;; The heap/allocator helpers (MAYBE-WRITE-TO-HEAP, ARCHIVE-NODE-VERSION,
;;; REAP-NODE-CHAIN) are plain DEFUNs, so the memory path simply never invokes
;;; them: a memory node keeps DATA live and DATA-POINTER 0.  That single fact
;;; makes ENSURE-NODE-BYTES a natural no-op (it only touches the heap when
;;; data-pointer > 0), and makes RESOLVE-VERSION-AT-EPOCH and REAP-OLD-VERSIONS
;;; short-circuit on the empty (prev-pointer 0) version chain without ever
;;; dereferencing the (nil) heap.  So the only overrides Step 2 needs are the two
;;; write appliers, the table lookup, and a no-op spatial pass (the real indexes,
;;; views and spatial index arrive in the next increments).
;;; ---------------------------------------------------------------------------

;; Read: the mem-table IS the authoritative store -- return the live node.  On a
;; LAZY table an untouched node is an LZNODE blob; materialize it on first touch
;; (fault-on-access) and swap the live node in, so subsequent lookups are direct.
(defmethod id-stored-p ((table mem-table) id)
  (and (mem-table-get table id) t))

(defmethod lookup-node ((table mem-table) key graph)
  (let ((v (mem-table-get table key)))
    (let ((node (if (lznode-p v) (mem-materialize table key v) v)))
      ;; Nodes reach the mem-table unstamped (peer apply, image restore), so
      ;; every node this hands out is stamped here (GH #53) -- but only when
      ;; wrong, so this hot read path stays a pure read (no cache-line write
      ;; on every lookup, matching the on-disk lookup-node above).
      (when (and (node-p node) (not (eq (node-graph node) graph)))
        (setf (node-graph node) graph))
      node)))

;; Create: publish the live node into the mem-table.  No heap write, no index
;; update yet (Step 3), no version chain (MVCC dropped).  Mirrors the on-disk
;; tx-create's node-head bookkeeping (revision / written-p / commit-epoch) so the
;; OCC validator and the read guards behave identically.
(defmethod apply-tx-write ((write tx-create) (graph memory-graph-mixin))
  (let ((table (tx-write-table write graph))
        (node (node write)))
    ;; DATA-POINTER 0 is essential: a node pulled from a hub arrives carrying the
    ;; HUB's heap address, but a memory node has no heap (data lives on the node),
    ;; so leaving it non-zero makes ensure-node-bytes / maybe-init-node-data try to
    ;; read the nil heap.  The wire/serialized bytes are already present, so the
    ;; data stays live.
    (setf (revision node) 0
          (written-p node) t
          (commit-epoch node) *commit-epoch*
          (prev-pointer node) 0
          (data-pointer node) 0
          ;; This override replaces FINALIZE-NODE, which stamps on the
          ;; on-disk path (GH #53).
          (node-graph node) graph)
    (mem-table-put table (id node) node)
    ;; Index maintenance mirrors the on-disk tx-create: type-index for every node,
    ;; plus ve/vev adjacency for edges (add-node-to-indexes dispatches).  Update /
    ;; delete don't touch the indexes (parity); the id stays and scans filter it.
    (add-node-to-indexes node graph
                         :unless-present *add-to-indexes-unless-present-p*))
  write)

;; Update (and, by inheritance, delete -- the node then carries DELETED-P):
;; publish the new immutable node by atomic slot replacement, so a lock-free
;; reader sees the whole old or new node, never a torn one.  No archive:
;; prev-pointer stays 0.
(defmethod apply-tx-write ((write tx-update) (graph memory-graph-mixin))
  (let ((new-node (node write))
        (old-node (old-node write))
        (table (tx-write-table write graph)))
    (setf (revision new-node) (ldb (byte 32 0) (1+ (revision old-node)))
          (commit-epoch new-node) *commit-epoch*
          (prev-pointer new-node) 0
          (data-pointer new-node) 0      ; never a heap address (see tx-create)
          ;; Stamp home graph, symmetric with tx-create above (GH #53).
          (node-graph new-node) graph
          (node-graph old-node) graph)
    (mem-table-put table (id new-node) new-node))
  write)

;; Spatial index maintenance (Step 4b): a memory-graph's per-(owner . slot) spatial
;; indexes are mem-backed (MAKE-GRAPH-SPATIAL-INDEX dispatches to MAKE-MEM-SPATIAL-
;; INDEX), so the BASE apply-tx-writes-to-spatial-index runs unchanged -- no memory
;; override needed (the Step-2 no-op is gone).

;;; ---------------------------------------------------------------------------
;;; Portable s-expr SNAPSHOT.  Durability on a memory-graph is the cl-store image
;;; (above) plus the retained journal; the SNAPSHOT generic is the separate
;;; portable / cross-impl compaction path (RECREATE-GRAPH reads its s-exprs).  It
;;; is deferred to a later increment.  CLOSE-GRAPH still calls it under :SNAPSHOT-P
;;; T, so provide a no-op (the cl-store checkpoint is done by the CLOSE-GRAPH
;;; :BEFORE method above, independently of this).
;;; ---------------------------------------------------------------------------

(defmethod snapshot ((graph memory-graph-mixin) &key &allow-other-keys)
  nil)

;;; ---------------------------------------------------------------------------
;;; Step 3 -- in-RAM index mirrors (decision #2: mirror ve/vev/type-index shapes).
;;;
;;; Each on-disk index maps a key to an INDEX-LIST (a heap pcons chain of ids);
;;; the in-RAM analogue maps the same key to a MEM-INDEX-LIST -- a hash set of
;;; ids (equalp on uuid arrays).  The high-level scans (MAP-VERTICES / MAP-EDGES /
;;; OUTGOING-EDGES / traversal) are unchanged: their primitives (GET-TYPE-INDEX-
;;; LIST, LOOKUP-VE-*-INDEX-LIST, LOOKUP-VEV-INDEX-LIST, MAP-INDEX-LIST, MAP-LHASH)
;;; are generic and dispatch onto these mem types.  Because a MEM-INDEX-LIST is a
;;; set, adds are inherently pushnew (dedup), so replay/rebuild is idempotent.
;;;
;;; Only tx-create touches the indexes (mirroring the on-disk path); a delete is a
;;; soft-delete that leaves the id in the index, and the scans filter it via the
;;; per-node DELETED-P / ACTIVE-EDGE-P guard after LOOKUP -- exact parity.
;;; ---------------------------------------------------------------------------

(defstruct (mem-index-list (:constructor %make-mem-index-list)
                           (:predicate mem-index-list-p))
  (ids (make-hash-table :test 'equalp)))  ; id (uuid) -> t ; set semantics

(declaim (inline make-mem-index-list))
(defun make-mem-index-list () (%make-mem-index-list))
(defun mem-index-list-add (mil id) (setf (gethash id (mem-index-list-ids mil)) t))
(defun mem-index-list-del (mil id) (remhash id (mem-index-list-ids mil)))

(defmethod map-index-list (fn (il mem-index-list) &key collect-p include-deleted-p)
  ;; The set holds ids only; the caller filters deleted nodes after LOOKUP, so
  ;; INCLUDE-DELETED-P is irrelevant here (mirrors how map-vertices/edges work).
  (declare (ignore include-deleted-p))
  (let ((acc '()))
    (maphash (lambda (id v)
               (declare (ignore v))
               (let ((r (funcall fn id))) (when collect-p (push r acc))))
             (mem-index-list-ids il))
    (when collect-p (nreverse acc))))

;;; type-index: type-id (integer) -> mem-index-list of node ids.
(defstruct (mem-type-index (:constructor %make-mem-type-index)
                           (:predicate mem-type-index-p))
  (data (make-hash-table :test 'eql
                         #+sbcl :synchronized #+sbcl t
                         #+ccl :shared #+ccl t
                         #+lispworks :single-thread #+lispworks nil
                         #+graph-db-ecl-sync-hash :synchronized
                         #+graph-db-ecl-sync-hash t)))
(defun make-mem-type-index () (%make-mem-type-index))

(defun %mem-ti-list (idx type-id &optional create)
  (or (gethash type-id (mem-type-index-data idx))
      (when create
        (setf (gethash type-id (mem-type-index-data idx)) (make-mem-index-list)))))

(defmethod get-type-index-list ((idx mem-type-index) (type-id integer))
  (%mem-ti-list idx type-id))

(defmethod type-index-push ((uuid array) (type-id integer) (idx mem-type-index)
                            &key unless-present)
  (declare (ignore unless-present))     ; set semantics => always pushnew
  (mem-index-list-add (%mem-ti-list idx type-id t) uuid))

(defmethod type-index-remove ((uuid array) (type-id integer) (idx mem-type-index))
  (let ((il (%mem-ti-list idx type-id)))
    (when il (mem-index-list-del il uuid))))

;;; ve-index: ve-key -> mem-index-list of edge ids (in and out are separate
;;; instances, as on disk).  ve-key / vev-key are structs, so EQUALP hashing keys
;;; them by (id-array, type-id) content -- the same identity VE-KEY-EQUAL uses.
(defstruct (mem-ve-index (:constructor %make-mem-ve-index)
                         (:predicate mem-ve-index-p))
  (data (make-hash-table :test 'equalp
                         #+sbcl :synchronized #+sbcl t
                         #+ccl :shared #+ccl t
                         #+lispworks :single-thread #+lispworks nil
                         #+graph-db-ecl-sync-hash :synchronized
                         #+graph-db-ecl-sync-hash t)))
(defun make-mem-ve-index () (%make-mem-ve-index))

(defmethod ve-index-push ((idx mem-ve-index) (key ve-key) (id array)
                          &key unless-present heap)
  ;; HEAP accepted for lambda-list congruence with the on-disk method; the
  ;; in-memory index-list needs no heap.
  (declare (ignore unless-present heap))
  (let ((il (or (gethash key (mem-ve-index-data idx))
                (setf (gethash key (mem-ve-index-data idx)) (make-mem-index-list)))))
    (mem-index-list-add il id)))

(defmethod ve-index-remove ((idx mem-ve-index) (key ve-key) (id array))
  (let ((il (gethash key (mem-ve-index-data idx))))
    (when il (mem-index-list-del il id))))

(defmethod lookup-ve-in-index-list ((key ve-key) (graph memory-graph-mixin))
  (gethash key (mem-ve-index-data (ve-index-in graph))))

(defmethod lookup-ve-out-index-list ((key ve-key) (graph memory-graph-mixin))
  (gethash key (mem-ve-index-data (ve-index-out graph))))

;;; vev-index: vev-key -> mem-index-list of edge ids.  add-to-vev-index inlines
;;; its lhash ops on disk (no vev-index-push generic), so override it directly.
(defstruct (mem-vev-index (:constructor %make-mem-vev-index)
                          (:predicate mem-vev-index-p))
  (data (make-hash-table :test 'equalp
                         #+sbcl :synchronized #+sbcl t
                         #+ccl :shared #+ccl t
                         #+lispworks :single-thread #+lispworks nil
                         #+graph-db-ecl-sync-hash :synchronized
                         #+graph-db-ecl-sync-hash t)))
(defun make-mem-vev-index () (%make-mem-vev-index))

(defmethod add-to-vev-index ((edge edge) (graph memory-graph-mixin) &key unless-present)
  (declare (ignore unless-present))
  (let* ((idx (vev-index graph))
         (key (make-vev-key :in-id (to edge) :out-id (from edge)
                            :type-id (type-id edge)))
         (il (or (gethash key (mem-vev-index-data idx))
                 (setf (gethash key (mem-vev-index-data idx)) (make-mem-index-list)))))
    (mem-index-list-add il (id edge))))

(defmethod remove-from-vev-index ((edge edge) (graph memory-graph-mixin))
  (let* ((idx (vev-index graph))
         (key (make-vev-key :in-id (to edge) :out-id (from edge)
                            :type-id (type-id edge)))
         (il (gethash key (mem-vev-index-data idx))))
    (when il (mem-index-list-del il (id edge)))))

(defmethod lookup-vev-index-list ((key vev-key) (graph memory-graph-mixin))
  (gethash key (mem-vev-index-data (vev-index graph))))

;; Hard node removal from the table -- used by the peer scope-exit purge
;; (PEER-PURGE-NODE), which drops a node that left the device's authority scope
;; straight from the vertex/edge table.  (The rest of that purge --
;; remove-from-{ve,vev,type}-index, remove-from-views, spatial-index-remove -- is
;; already generic and runs on the mem backing.)
(defmethod lhash-remove ((table mem-table) key)
  (mem-table-rem table key))

;;; Untyped MAP-VERTICES / MAP-EDGES scan: walk the mem-table, yielding the same
;;; (id . node) cons the lhash method yields.  An untyped scan inherently touches
;;; every node, so on a LAZY table it materializes each LZNODE (swapping the live
;;; node in) -- callers always receive live nodes.
(defmethod map-lhash (fn (table mem-table) &key collect-p)
  (let ((result nil))
    (maphash (lambda (id v)
               (let* ((node (if (lznode-p v) (mem-materialize table id v) v))
                      (r (funcall fn (cons id node))))
                 (when collect-p (push r result))))
             (mem-table-data table))
    (when collect-p (nreverse result))))

;;; ---------------------------------------------------------------------------
;;; Step 4c -- views on the in-RAM skip-list.
;;;
;;; A view's ordered map is created through MAKE-VIEW-SKIP-LIST (the seam added in
;;; views.lisp); a memory-graph returns an in-RAM mem-skip-list with the same view
;;; comparison/sentinels the heap list uses, so all view maintenance (add-to-view
;;; / view-plan.lisp) and querying (map-view /
;;; invoke-graph-view / map-reduced-view) run UNCHANGED -- add/remove/find/update-
;;; in-skip-list and the cursors are all generic now.
;;; ---------------------------------------------------------------------------

(defmethod make-view-skip-list ((graph memory-graph-mixin) view)
  (make-mem-skip-list
   :key-equal 'reduce-equal
   :key-comparison (if (eql :greaterp (view-sort-order view))
                       'reduce-comp-greaterp 'reduce-comp-lessp)
   :value-equal 'equal
   :head-key (if (eql :greaterp (view-sort-order view))
                 (list +max-sentinel+ +max-key+) (list +min-sentinel+ +null-key+))
   :head-value nil
   :tail-key (if (eql :greaterp (view-sort-order view))
                 (list +min-sentinel+ +null-key+) (list +max-sentinel+ +max-key+))
   :tail-value nil
   :duplicates-allowed-p nil))

;; On open, the base RESTORE-VIEWS reconstructs the view OBJECTS from views.dat (a
;; memory-graph's views have no heap pointer, so it opens no skip-list -- the
;; view-skip-list is left NIL).  Then, if the image carried a view dump
;; (*MEMORY-IMAGE-VIEW-DUMP*, a v2 image), each view's mem-skip-list is rebuilt via
;; MAKE-VIEW-SKIP-LIST and repopulated STRUCTURALLY from the dumped entries -- no
;; map, no reduce, no node scan (the fast-open path, #50).  Otherwise it falls back
;; to REGENERATE-ALL-VIEWS (rebuild-on-open) from the restored nodes.
(defmethod restore-views ((graph memory-graph-mixin))
  (call-next-method)
  (let ((*graph* graph)
        (dump *memory-image-view-dump*))
    (if (listp dump)
        (dolist (vd dump)
          (destructuring-bind (class-name view-name entries) vd
            (let ((view (lookup-view graph class-name view-name)))
              (when view
                (let ((sl (make-view-skip-list graph view)))
                  (setf (view-skip-list view) sl)
                  (%load-mem-skip-list sl entries))))))
        (regenerate-all-views graph))))
