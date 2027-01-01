;;;; count-index.lisp -- a counting index: a counter pair per leading
;;;; prefix of a node's tuple, maintained at commit apply, so a listing
;;;; with counts is a lookup (GH #361).  Spec: docs/superpowers/specs/
;;;; 2026-09-08-count-index-design.md.  Parallel to index.lisp on the
;;;; DEF-UNIQUE pattern: own registry, own graph slot, own sidecar,
;;;; id-free keys (facts note §X).

(in-package #:graph-db)

;;; --------------------------------------------------------------------
;;; Registry (spec §2.1)
;;; --------------------------------------------------------------------

(defvar *schema-count-metadata* (make-hash-table)
  "graph-name -> list of COUNT-INDEX-SPECs (newest first): the
DEF-COUNT-INDEX registry, reconciled at open by INSTALL-COUNT-INDEXES.")

(defstruct (count-index-spec (:constructor make-count-index-spec))
  owner-name slot-names graph-name canonicalize name current-p)

(defun count-index-spec-identity (spec)
  "See %SPEC-IDENTITY: one identity rule across registries (GH #140)."
  (%spec-identity (count-index-spec-owner-name spec)
                  (count-index-spec-slot-names spec)
                  (count-index-spec-name spec)))

(defun register-count-index-spec (spec)
  "Record SPEC, replacing one of the same identity in place."
  (let* ((g (count-index-spec-graph-name spec))
         (id (count-index-spec-identity spec))
         (existing (gethash g *schema-count-metadata*))
         (hit (find id existing :key #'count-index-spec-identity
                                :test #'equal)))
    (setf (gethash g *schema-count-metadata*)
          (if hit (substitute spec hit existing) (cons spec existing))))
  spec)

(defun unregister-count-index-spec (owner-name graph-name
                                    &key slot-names name)
  "Withdraw the declaration identified by (OWNER . NAME) or (OWNER .
SLOT-NAMES); T if one was withdrawn, NIL silently otherwise."
  (let* ((id (%spec-identity owner-name (%normalize-slots slot-names) name))
         (existing (gethash graph-name *schema-count-metadata*))
         (hit (find id existing :key #'count-index-spec-identity
                                :test #'equal)))
    (when hit
      (setf (gethash graph-name *schema-count-metadata*)
            (remove hit existing))
      t)))

(defun %registered-count-index-specs (graph)
  "Count specs registered for GRAPH, de-duped by identity, newest wins."
  (let ((seen (make-hash-table :test 'equal)) (result '()))
    (dolist (spec (gethash (graph-name graph) *schema-count-metadata*))
      (let ((k (count-index-spec-identity spec)))
        (unless (gethash k seen)
          (setf (gethash k seen) t)
          (push spec result))))
    (nreverse result)))

(defun %count-spec-for (owner-name slot-names graph)
  "The live count spec covering (OWNER-NAME . SLOT-NAMES) for GRAPH, or
NIL.  Count indexes come only from DEF-COUNT-INDEX (no MOP arm), so
absence is positive evidence to drop a sidecar record."
  (find-if (lambda (s)
             (and (eq (count-index-spec-owner-name s) owner-name)
                  (equal (count-index-spec-slot-names s) slot-names)))
           (%registered-count-index-specs graph)))

(defun %count-index-spec-declared-p (owner-name slot-names graph)
  (and (%count-spec-for owner-name slot-names graph) t))

(defun %applicable-count-index-specs (class graph)
  "The count specs applying to CLASS: the owner is CLASS or an ancestor
and every slot exists in CLASS (as %APPLICABLE-INDEX-DESCRIPTORS)."
  (when (class-finalized-p class)
    (loop for spec in (%registered-count-index-specs graph)
          when (and (subtypep (class-name class)
                              (count-index-spec-owner-name spec))
                    (every (lambda (s) (%slot-present-p class s))
                           (count-index-spec-slot-names spec)))
          collect spec)))

(defmacro def-count-index (owner-class slots graph-name
                           &key name current-p canonicalize)
  "Declare a counting index on OWNER-CLASS.SLOTS in GRAPH-NAME: a
counter pair (ALL . CURRENT) per leading prefix of each node's tuple,
maintained at commit apply (GH #361).  CURRENT-P names a one-argument
predicate, funcalled at maintenance; NIL keeps ALL only.
:CANONICALIZE is an optional 1-arg function (symbol / #'fn / lambda
form), or a positional list of one per slot, applied to a component
before keying.  Declarative and idempotent like DEF-INDEX: registers,
builds now if the graph is open, while commits to it wait.  Trap: counts
are live at commit granularity (spec R1).  Re-evaluating an unchanged
declaration is a no-op; to adopt a changed :CURRENT-P or :CANONICALIZE
on an open graph, run REBUILD-COUNT-INDEXES -- the built map keeps the
ones it was created with.  Across a close and an open the two differ: a
changed CURRENT-P is detected at open (its symbol is in the sidecar
record) and the map rebuilt, but the canonicalizer is not stored, so a
map keyed under the old one is restored as it is -- run
REBUILD-COUNT-INDEXES after the open, as DEF-INDEX's
changed-canonicalizer contract asks
(GH #363)."
  `(let ((spec (make-count-index-spec
                :owner-name ',owner-class
                :slot-names (%normalize-slots ',slots)
                :graph-name ',graph-name
                :name ',name
                :current-p ',current-p
                :canonicalize ,(when canonicalize `',canonicalize))))
     ;; Or a commit planned before would not count its nodes (GH #10061).
     (let ((g (lookup-graph ',graph-name)))
       (with-commits-held-off (g)
         (register-count-index-spec spec)
         (when g (%ensure-count-index-built g spec))))
     spec))

(defmacro undef-count-index (owner-class graph-name &key slots name)
  "Withdraw a DEF-COUNT-INDEX declaration; warns when nothing matched
(GH #152).  Trap: the built map is reclaimed only at the next open (a
REBUILD-COUNT-INDEXES drops it sooner), and until then it keeps
answering queries -- unmaintained, the write path skipping a spec no
longer declared."
  `(%withdrawn-p (unregister-count-index-spec ',owner-class ',graph-name
                                              :slot-names ',slots
                                              :name ',name)
                 :count-index ',owner-class ',graph-name ',name ',slots))

;;; --------------------------------------------------------------------
;;; The map (spec §2.2)
;;; --------------------------------------------------------------------

;; BUILT-P: T only after a full scan or a sidecar restore -- what
;; INSTALL-COUNT-INDEXES keys on.  The write path creates no map
;; (%COUNT-INDEX-TO-MAINTAIN), so a registered map is a built one
;; (GH #361).
(defstruct (count-index (:constructor %make-count-index))
  owner-name slot-names canonicalizers current-p skip-list built-p)

(defgeneric make-count-skip-list (graph)
  (:documentation "The ordered map backing a count index: keys (DEPTH
V1 ... VK) with no trailing id, under %INDEX-VALUE-LESSP / EQUAL, plain
SERIALIZE codec (GH #361, facts X4/X5).  A MEM-SKIP-LIST on a memory
graph.")
  (:method ((graph graph))
    (make-heap-index (graph-index-backend graph) (indexes graph)
                     '%index-value-lessp
                     :head-key (list +min-sentinel+)
                     :tail-key (list +max-sentinel+)
                     :key-equal 'key-equal
                     :key-serializer 'serialize
                     :key-deserializer 'deserialize))
  (:method ((graph memory-graph-mixin))
    (make-mem-skip-list :key-equal 'key-equal
                        :key-comparison '%index-value-lessp
                        :value-equal 'equal
                        :head-key (list +min-sentinel+) :head-value nil
                        :tail-key (list +max-sentinel+) :tail-value nil
                        :duplicates-allowed-p nil)))

(defun %open-count-skip-list (graph address backend)
  "Reopen a persisted count map at ADDRESS (Task 4's restore)."
  (open-heap-index backend :address address :heap (indexes graph)
                   :comparison '%index-value-lessp :key-equal 'key-equal
                   :key-serializer 'serialize
                   :key-deserializer 'deserialize))

(defun %count-registry (graph)
  (or (count-indexes graph)
      (setf (count-indexes graph)
            (make-hash-table :test 'equal
                             #+sbcl :synchronized #+sbcl t
                             #+ccl :shared #+ccl t
                             #+graph-db-ecl-sync-hash :synchronized
                             #+graph-db-ecl-sync-hash t))))

(defun %make-fresh-count-index (graph spec)
  "An empty COUNT-INDEX for SPEC with its own map, REGISTERED NOWHERE:
what a build scans into before publishing it, so the registry never
holds a half-filled map (spec §2.3)."
  (let* ((slot-names (count-index-spec-slot-names spec))
         (cix (%make-count-index
               :owner-name (count-index-spec-owner-name spec)
               :slot-names slot-names
               :canonicalizers (%resolve-index-canonicalizers
                                (count-index-spec-canonicalize spec)
                                (length slot-names))
               :current-p (count-index-spec-current-p spec))))
    (setf (count-index-skip-list cix) (make-count-skip-list graph))
    cix))

(defun %count-index-to-maintain (graph spec)
  "SPEC's registered COUNT-INDEX in GRAPH -- keyed (owner . slot-names),
separate from the secondary registry so both kinds may share an owner
and slots (facts X1) -- or NIL after marking GRAPH's maps stale.  The
WRITE path's entry, and it creates NOTHING: a map materialised here
would hold only the writes it saw and answer a silently wrong 0 0 for
the rest of the population, so an unregistered spec is left to the next
query's rebuild by scan (GH #361, spec §2.3, R8).  Only a build creates
a map: %MAKE-FRESH-COUNT-INDEX, published by
%INSTALL-BUILT-COUNT-INDEX."
  (let* ((reg (count-indexes graph))
         (cix (and reg (gethash (%count-index-key spec) reg))))
    (cond (cix)
          (t (setf (count-indexes-stale-p graph) t) nil))))

;;; --------------------------------------------------------------------
;;; Counter steps (spec §2.3)
;;; --------------------------------------------------------------------

(defun %count-tuple (cix node)
  "NODE's canonical components for CIX, +NULL-COMPONENT+ for a null;
NIL when every component is null or one is a geometry (nothing to
count) -- the write-side mirror of %INDEX-TUPLE-KEY."
  (let ((slots (count-index-slot-names cix)))
    (when (%tuple-indexable-p node slots)
      (multiple-value-bind (key any)
          (%canonical-components
           (mapcar (lambda (s) (slot-value node s)) slots)
           (count-index-canonicalizers cix))
        (when any key)))))

(defun %current-p (cix node)
  "1 when CIX's CURRENT-P holds on NODE, else 0 (0 with no predicate)."
  (let ((p (count-index-current-p cix)))
    (if (and p (funcall p node)) 1 0)))

(defvar *count-plan* nil
  "While a commit's count plan is made, the table %COUNT-ADJUST adds
its deltas to instead of writing them (GH #521, count-journal.lisp).")
(declaim (ftype (function (t t t t) t) %count-plan-add))

(defvar *count-tally* nil
  "While a build walks its nodes, the COUNT-BUILD %COUNT-ADJUST adds
its deltas to instead of writing them (GH #538).")

(defvar *count-tally-limit* 2000000
  "The keys a count build may hold in memory before it writes them to
their maps and goes on; about 280 bytes a key on SBCL (GH #538, design
F6).")

;; One root owner's build: TABLES maps each fresh COUNT-INDEX to an
;; EQUAL table of the key's KEY-HASH-FORM -> (key all . current) (GH
;; #577), WRITTEN lists the maps that
;; hold keys already, KEYS counts the keys now in TABLES.
(defstruct (count-build (:constructor %make-count-build))
  (tables (make-hash-table :test 'eq))
  (written '())
  (keys 0))

(defun %count-tally-add (cix components d-all d-current)
  "Add a delta to *COUNT-TALLY*: %COUNT-ADJUST's work while a build
walks.  COMPONENTS is kept, as the key's tail."
  (let* ((build *count-tally*)
         (table (gethash cix (count-build-tables build)))
         (key (cons (length components) components))
         (form (key-hash-form key))
         (entry (gethash form table)))
    (if entry
        (progn (incf (cadr entry) d-all)
               (incf (cddr entry) d-current))
        (progn (setf (gethash form table) (list* key d-all d-current))
               (incf (count-build-keys build))))))

(defun %count-adjust (cix components d-all d-current)
  "Add D-ALL / D-CURRENT to the pair under COMPONENTS in CIX: create the
key, remove it when ALL reaches 0 (R4).  Read then branch --
UPDATE-IN-SKIP-LIST inserts on the on-disk backends and not on the
memory one -- and pass the old value so the update stays in place
(facts X2, B8).  No lock of its own (R9).  While *COUNT-PLAN* is bound
the delta is planned, not written; while *COUNT-TALLY* is, tallied."
  (when *count-tally*
    (return-from %count-adjust
      (%count-tally-add cix components d-all d-current)))
  (when *count-plan*
    (return-from %count-adjust
      (%count-plan-add cix components d-all d-current)))
  (let* ((sl (count-index-skip-list cix))
         (key (cons (length components) (copy-list components)))
         (node (find-in-skip-list sl key))
         (old (and node (%sn-value node)))
         (all (+ (if old (car old) 0) d-all))
         (current (and (count-index-current-p cix)
                       (+ (if old (or (cdr old) 0) 0) d-current))))
    (cond ((<= all 0)
           (when node (remove-from-skip-list sl key)))
          ((null node)
           (add-to-skip-list sl key (cons all current)))
          (t (update-in-skip-list sl key (cons all current) old)))))

;; Tests swap these with (SETF FDEFINITION); ECL needs NOTINLINE for the
;; swap to reach same-file callers (GH #428, as mmap.lisp).
(declaim (notinline %count-node %begin-count-build
                   %flush-count-tally))
(defun %count-node (cix node d-all d-current)
  "Apply D-ALL / D-CURRENT for NODE at every leading prefix of its
tuple; nothing for a tuple that is not countable."
  (let ((tuple (%count-tuple cix node)))
    (when tuple
      (loop for k from 1 to (length tuple)
            do (%count-adjust cix (subseq tuple 0 k) d-all d-current)))))

;;; --------------------------------------------------------------------
;;; Maintenance (spec §2.3): a pass beside the secondary one at every
;;; apply, serialised by the manager lock / the device writer (R9).
;;; --------------------------------------------------------------------

(defgeneric apply-tx-write-to-count-indexes (write graph)
  (:documentation "Adjust GRAPH's count indexes for one transaction
WRITE; nothing for a write kind with no method.")
  (:method (write graph) (declare (ignore write graph)) nil))

(defun %count-specs-for (node graph)
  "GRAPH's count specs applying to NODE's class, as a list."
  (%applicable-count-index-specs (class-of node) graph))

(defmethod apply-tx-write-to-count-indexes ((write tx-create) graph)
  (let ((node (node write)))
    (dolist (spec (%count-specs-for node graph))
      (let ((cix (%count-index-to-maintain graph spec)))
        (when cix
          (%count-node cix node 1 (%current-p cix node)))))))

(defun %count-release (node graph)
  "Subtract NODE's contribution once, at every prefix, from each BUILT
count index of GRAPH that applies to it; a spec with no map is marked
stale instead (%COUNT-INDEX-TO-MAINTAIN)."
  (dolist (spec (%count-specs-for node graph))
    (let ((cix (%count-index-to-maintain graph spec)))
      (when cix
        (%count-node cix node -1 (- (%current-p cix node)))))))

(defmethod apply-tx-write-to-count-indexes ((write tx-update) graph)
  ;; A deleted NEW node is a release and nothing more, as in the
  ;; secondary method (index.lisp).  Otherwise -- tuple unchanged:
  ;; CURRENT moves by the predicate's flip; tuple changed: the old
  ;; contribution leaves, the new one arrives.
  (let ((old (old-node write)) (new (node write)))
    (when (deleted-p new)
      (return-from apply-tx-write-to-count-indexes
        (%count-release old graph)))
    (dolist (spec (%count-specs-for new graph))
      (let ((cix (%count-index-to-maintain graph spec)))
        (when cix
          (let ((ot (%count-tuple cix old))
                (nt (%count-tuple cix new)))
            (if (equal ot nt)
                (let ((d (- (%current-p cix new) (%current-p cix old))))
                  (unless (or (zerop d) (null nt))
                    (loop for k from 1 to (length nt)
                          do (%count-adjust cix (subseq nt 0 k) 0 d))))
                (progn
                  (%count-node cix old -1 (- (%current-p cix old)))
                  (%count-node cix new 1 (%current-p cix new))))))))))

;; TX-DELETE is a TX-UPDATE subclass: subtract the old node ONCE (the
;; secondary method releases twice; a counter cannot, facts C12).
(defmethod apply-tx-write-to-count-indexes ((write tx-delete) graph)
  (%count-release (old-node write) graph))

(defun apply-tx-writes-to-count-indexes (writes graph)
  "The count pass of an apply (GH #361).  Under *ADD-TO-INDEXES-UNLESS-
PRESENT-P* -- crash-recovery replay and a device re-pull, which may
apply a write twice -- it counts nothing and marks the maps stale (R8).
Nothing at all for a graph with no count declarations."
  (when (gethash (graph-name graph) *schema-count-metadata*)
    (if *add-to-indexes-unless-present-p*
        (setf (count-indexes-stale-p graph) t)
        (dolist (write writes)
          (apply-tx-write-to-count-indexes write graph)))))

(defun %count-purge (node graph)
  "PEER-PURGE-NODE's count release: the node leaves without a write."
  (%count-release node graph))

;;; --------------------------------------------------------------------
;;; Build, install, rebuild (spec §2.3-2.4)
;;; --------------------------------------------------------------------

(defun %count-index-key (spec)
  (cons (count-index-spec-owner-name spec)
        (count-index-spec-slot-names spec)))

(defun %retire-count-map (graph cix)
  "Hand CIX's map to GRAPH's retired list, which CLOSE-GRAPH frees.  A
rebuild must never free pages under a live MAP-COUNT-INDEX cursor --
readers hold no lock (spec §2.3) -- so the swap is per key and the old
map waits for the close.  NIL for a NIL CIX or a memory map.  Returns
NIL."
  (let ((sl (and cix (count-index-skip-list cix))))
    (when (and sl (view-index-p sl))
      (push sl (retired-count-maps graph))))
  nil)

(defun %free-retired-count-maps (graph)
  "Free the heap pages of the maps GRAPH's rebuilds retired: CLOSE-GRAPH
is the one moment no reader can be mid-cursor (spec §2.3).  A failure
warns rather than aborting the close.  Returns NIL."
  (dolist (sl (retired-count-maps graph))
    (handler-case (delete-view-index sl)
      (error (e)
        (warn "could not free a retired count map: ~A" e))))
  (setf (retired-count-maps graph) nil))

(defun %close-heap-indexes (graph)
  "Close every on-disk ordered map GRAPH holds -- views, unique,
secondary, count and spatial -- so each skip list frees the nodes its
removals deferred (GH #637).  For CLOSE-GRAPH: no reader can be
mid-walk.  A failure warns, as the retired maps' free does.  => NIL.
Here because this file loads after each registry's struct."
  (flet ((close-each (table accessor)
           (when table
             (maphash (lambda (k index)
                        (declare (ignore k))
                        (handler-case
                            (close-view-index (funcall accessor index))
                          (error (e)
                            (warn "could not free an index's removed ~
                                   nodes: ~A" e))))
                      table))))
    (maphash (lambda (class-name group)
               (declare (ignore class-name))
               (close-each (view-group-table group) #'view-skip-list))
             (views graph))
    (close-each (unique-indexes graph) #'unique-index-skip-list)
    (close-each (secondary-indexes graph) #'slot-index-skip-list)
    (close-each (count-indexes graph) #'count-index-skip-list)
    (close-each (spatial-indexes graph) #'spatial-index-skip-list))
  nil)

(defun %install-built-count-index (graph spec cix)
  "Publish the finished CIX as SPEC's map in GRAPH and retire the one it
replaces; returns CIX.  ONE store, and the map is complete before it:
%COUNT-REFRESH takes the manager lock only when the stale flag is set,
so a lock-free reader must see either the old whole map or the new one
-- never an absent key (which reads a silently wrong 0 0) nor a
half-scanned map (spec §2.3)."
  (let* ((reg (%count-registry graph))
         (key (%count-index-key spec))
         (old (gethash key reg)))
    (setf (gethash key reg) cix)
    (when old (%retire-count-map graph old))
    cix))

;; A build (GH #538; docs/superpowers/specs/
;; 2026-12-04-count-recount-design.md): one walk of each root owner,
;; the counts tallied in memory, each map written once and published
;; whole.

(defun %begin-count-build (graph spec)
  "A fresh, unregistered COUNT-INDEX for SPEC, about to be built by
scan.  Called once for each map a build makes."
  (%make-fresh-count-index graph spec))

(defun %count-build-groups (specs)
  "SPECS as a list of (ROOT . SPECS): ROOT an owner that is a subclass
of no other owner among them, with the specs whose owners are ROOT or
its subclasses, in their order (design F1)."
  (let* ((owners (remove-duplicates
                  (mapcar #'count-index-spec-owner-name specs)))
         (groups (loop for owner in owners
                       unless (some (lambda (other)
                                      (and (not (eq owner other))
                                           (subtypep owner other)))
                                    owners)
                         collect (list owner))))
    (dolist (spec specs)
      (let ((owner (count-index-spec-owner-name spec)))
        (push spec (cdr (find-if (lambda (group)
                                   (or (eq owner (car group))
                                       (subtypep owner (car group))))
                                 groups)))))
    (dolist (group groups groups)
      (setf (cdr group) (nreverse (cdr group))))))

(defun %write-count-tally (cix table fresh-p)
  "TABLE's pairs into CIX's map.  FRESH-P when the map holds no key: a
skip list is then written greatest key first with no search, another
backend by adds, least key first.  Otherwise each pair is an
adjustment, as a commit makes (design F4, F6)."
  (let ((sl (count-index-skip-list cix))
        (current-p (count-index-current-p cix))
        ;; Each (key all . current).
        (entries (loop for entry being the hash-values of table
                       collect entry)))
    (flet ((value (entry)
             (cons (cadr entry) (and current-p (cddr entry))))
           (sorted (lessp)
             (sort entries lessp :key #'car)))
      (cond ((not fresh-p)
             (dolist (entry entries)
               (%count-adjust cix (rest (car entry))
                              (cadr entry) (cddr entry))))
            ((skip-list-p sl)
             (dolist (entry (sorted (lambda (a b)
                                      (%index-value-lessp b a))))
               (push-first-in-fresh-skip-list sl (car entry)
                                              (value entry))))
            (t
             (dolist (entry (sorted #'%index-value-lessp))
               (add-to-skip-list sl (car entry) (value entry))))))))

(defun %flush-count-tally (build)
  "Write BUILD's tallies to their maps and empty them."
  ;; Unbound, or an adjustment below would be tallied again.
  (let ((*count-tally* nil))
    (maphash (lambda (cix table)
               (when (plusp (hash-table-count table))
                 (%write-count-tally
                  cix table
                  (not (member cix (count-build-written build))))
                 (pushnew cix (count-build-written build))
                 (clrhash table)))
             (count-build-tables build)))
  (setf (count-build-keys build) 0))

(defun %build-count-group (graph root specs)
  "Build SPECS, whose owners are ROOT or its subclasses, from one walk
of ROOT's live nodes, and publish each map whole
(%INSTALL-BUILT-COUNT-INDEX, which retires the one it replaces).  A
node feeds the maps a commit would adjust for it; the walk passes no
deleted node, and one bad node is tolerated, as %BUILD-INDEX-FOR-SPEC
does (design F1 to F6)."
  (let* ((build (%make-count-build))
         (entries (mapcar (lambda (spec)
                            (cons (%count-index-key spec)
                                  (%begin-count-build graph spec)))
                          specs))
         (by-class (make-hash-table :test 'eq)))
    (dolist (entry entries)
      (setf (gethash (cdr entry) (count-build-tables build))
            (make-hash-table :test 'equal)))
    (labels ((maps-for (class)
               (multiple-value-bind (maps known-p)
                   (gethash class by-class)
                 (if known-p
                     maps
                     (setf (gethash class by-class)
                           (loop for spec
                                   in (%applicable-count-index-specs
                                       class graph)
                                 for entry
                                   = (assoc (%count-index-key spec)
                                            entries :test #'equal)
                                 when entry collect (cdr entry))))))
             (count-node (node)
               (dolist (cix (maps-for (class-of node)))
                 (ignore-errors
                  (%count-node cix node 1 (%current-p cix node))))
               (when (>= (count-build-keys build)
                         *count-tally-limit*)
                 (%flush-count-tally build))))
      (let ((*count-tally* build))
        ;; ROOT may be a mix-in over both kinds (GH #631).
        (map-nodes-inheriting #'count-node graph root
                              :record-reads nil)))
    (%flush-count-tally build)
    (loop for spec in specs
          for (nil . cix) in entries
          do (setf (count-index-built-p cix) t)
             (%install-built-count-index graph spec cix))))

(defun %build-count-indexes (graph specs)
  "Build a map for each of SPECS by scan and publish it; returns NIL.
Trap: the scan is authority, not a read of the caller's view -- it
reads committed live state under no transaction and no snapshot (R1,
GH #92)."
  (let ((*transaction* nil)
        (*read-snapshots* nil))
    (loop for (root . group) in (%count-build-groups specs)
          do (%build-count-group graph root group))))

(defun %count-index-built (graph spec)
  "SPEC's COUNT-INDEX in GRAPH when it is BUILT-P, else NIL."
  (let* ((reg (count-indexes graph))
         (cix (and reg (gethash (%count-index-key spec) reg))))
    (and cix (count-index-built-p cix) cix)))

(defun %ensure-count-index-built (graph spec)
  "SPEC's COUNT-INDEX in GRAPH, scanned unless it is already BUILT-P.
Trap: BUILT-P, not registry presence, is the test -- a map left
unmarked by anything but a scan or a restore is rebuilt here."
  (or (%count-index-built graph spec)
      (progn
        (%build-count-indexes graph (list spec))
        ;; The file names a map when it is built (GH #520).
        (save-count-index-roots graph)
        (%count-index-built graph spec))))

(defun install-count-indexes (graph)
  "Scan-build every count index declared for GRAPH that is not BUILT-P,
in one build: one the sidecar did not cover, or one whose declaration
is new since the last close.  A map already built (restored or
scanned) is left alone."
  (let ((unbuilt (remove-if (lambda (spec)
                              (%count-index-built graph spec))
                            (%registered-count-index-specs graph))))
    (when unbuilt
      (%build-count-indexes graph unbuilt)
      (save-count-index-roots graph))))

(defun rebuild-count-indexes (graph)
  "Rebuild every count map GRAPH declares by scan, clearing the stale
flag (R8); returns GRAPH.  Each map is built fresh and swapped in, the
one it replaces retired for CLOSE-GRAPH to free -- a rebuild frees no
pages mid-session (spec §2.3).  A map whose declaration is gone is
retired outright.  Authoritative and idempotent, and the only repair for
a re-applied write (facts X7).  A LAZY memory graph is a no-op that
clears the flag: it keeps no count maps and every query answers the
declared-but-unbuilt 0 0.  Commits to GRAPH wait meanwhile.  Trap: the
flag is cleared BEFORE the scan -- see %COUNT-REFRESH."
  ;; A LAZY memory graph faults nodes in on touch, so a scan would
  ;; materialise every LZNODE blob -- the trade memory-graph.lisp makes
  ;; for the ordered indexes too (docs/general-index-design.md §6b).
  (when (and (typep graph 'memory-graph-mixin) (lazy-p graph))
    (setf (count-indexes-stale-p graph) nil)
    (return-from rebuild-count-indexes graph))
  (with-commits-held-off (graph)
    (let ((reg (count-indexes graph))
          (undeclared '()))
      (when reg
        (maphash (lambda (k cix)
                   (unless (%count-spec-for (car k) (cdr k) graph)
                     (push (cons k cix) undeclared)))
                 reg)
        (dolist (entry undeclared)
          (%retire-count-map graph (cdr entry))
          (remhash (car entry) reg))))
    ;; Cleared BEFORE the scan: a device writer sets the flag without the
    ;; manager lock, so a pull landing mid-scan must survive this rebuild
    ;; and be repaired by the next one (GH #361, R8).
    (setf (count-indexes-stale-p graph) nil)
    (%build-count-indexes graph (%registered-count-index-specs graph))
    ;; The file names the fresh maps now: left naming the ones they
    ;; replaced, an unclean close reopens those, counters stale (GH #520).
    (save-count-index-roots graph))
  graph)

;;; --------------------------------------------------------------------
;;; Persistence (spec §2.4): an own sidecar, byte-compatible with
;;; nothing else -- the secondary one is untouched in both directions.
;;; --------------------------------------------------------------------

(defun count-index-root-file (location)
  (format nil "~A/count-indexes.dat" location))

(defun save-count-index-roots (graph)
  "Persist (owner slot-names address backend-tag current-p) per on-disk
count map of GRAPH; no-op with no heap (memory) or no maps.  Called at
CLOSE-GRAPH, unguarded like the other index saves: a stale root is
silently wrong (GH #361).  CURRENT-P is the predicate SYMBOL the pairs
were computed under, so the restore can refuse a map computed under
another one.  Trap: BUILT-P is not stored -- the restore re-marks it, or
every open would rescan and discard the sidecar."
  (when (and (indexes graph) (count-indexes graph))
    (let ((roots '()))
      (maphash (lambda (k cix)
                 (declare (ignore k))
                 (let ((sl (count-index-skip-list cix)))
                   (when (and sl (view-index-p sl))
                     (push (list (count-index-owner-name cix)
                                 (count-index-slot-names cix)
                                 (view-index-address sl)
                                 (view-index-backend-tag sl)
                                 (count-index-current-p cix))
                           roots))))
               (count-indexes graph))
      (%atomic-cl-store roots (count-index-root-file (location graph))))))

(defun %count-root-spec (graph record)
  "The live declaration the sidecar RECORD's map reopens under, or NIL:
withdrawn, re-shaped, or naming another CURRENT-P, which is a
withdrawal for this record (GH #361)."
  (destructuring-bind (owner stored-slots address
                       &optional backend current-p) record
    (declare (ignore address backend))
    (let ((declared (%count-spec-for owner
                                     (%normalize-slots stored-slots)
                                     graph)))
      (and declared
           (eq current-p (count-index-spec-current-p declared))
           declared))))

(defun %restore-one-count-root (graph record)
  "Reopen one sidecar RECORD of GRAPH into the count registry, or -- its
declaration withdrawn, re-shaped, or now naming a different CURRENT-P --
reclaim its pages, this open being the moment nothing can be mid-read
(GH #147).  Returns NIL.  Trap: a CURRENT-P mismatch is a reclaim, not a
restore: the stored CURRENT counters were computed under the predicate
the record names, and adopting them under the live one would answer a
silently wrong CURRENT until something rebuilt; INSTALL-COUNT-INDEXES
scan-builds the map instead (GH #361)."
  (destructuring-bind (owner stored-slots address
                       &optional (backend :skip-list) current-p) record
    (declare (ignorable current-p))
    (let* ((slot-names (%normalize-slots stored-slots))
           (spec (%count-root-spec graph record)))
      (if spec
          (let ((reg (%count-registry graph))
                (key (cons owner slot-names)))
            (%retire-count-map graph (gethash key reg))
            (setf (gethash key reg)
                  (%make-count-index
                   :owner-name owner
                   :slot-names slot-names
                   ;; From the live declaration, never the file: neither
                   ;; a function nor a predicate symbol is stored.
                   :canonicalizers
                   (%resolve-index-canonicalizers
                    (count-index-spec-canonicalize spec)
                    (length slot-names))
                   :current-p (count-index-spec-current-p spec)
                   ;; A restored map is complete; BUILT-P is not
                   ;; persisted, so the restore is what marks it.
                   :built-p t
                   :skip-list (%open-count-skip-list graph address
                                                     backend))))
          (handler-case
              (progn
                (delete-view-index
                 (%open-count-skip-list graph address backend))
                (log:info "reclaimed count index ~A.~A: withdrawn or its ~
CURRENT-P changed (GH #147, #361)" owner slot-names))
            (error (e)
              (warn "could not reclaim retired count index ~A.~A: ~A"
                    owner slot-names e))))))
  nil)

(defun restore-count-index-roots (graph)
  "Reopen GRAPH's count maps from the sidecar -- no node scan.  T when
one was present and readable, the empty case included (as the secondary
restore); NIL to fall back to REBUILD-COUNT-INDEXES.  Trap: a failure
part-way through the records returns NIL with the records already
restored still registered, so the caller's REBUILD-COUNT-INDEXES
rebuilds every map by scan and retires those (correct, not free); a file
that simply covers fewer specs than are declared restores what it has
and INSTALL-COUNT-INDEXES builds the rest."
  (let ((file (count-index-root-file (location graph))))
    (when (probe-file file)
      (handler-case
          (let ((records (cl-store:restore file)))
            ;; The file drops a record before its pages go (GH #520).
            (%drop-retired-roots
             file records
             (lambda (r) (not (%count-root-spec graph r))))
            (dolist (r records t)
              (%restore-one-count-root graph r)))
        (error (e)
          (warn "Count index sidecar ~A is unreadable (~A); rebuilding ~
from live nodes, which are authoritative." file e)
          nil)))))

;;; --------------------------------------------------------------------
;;; Queries (spec §2.5)
;;; --------------------------------------------------------------------

(defun %count-refresh (graph)
  "Rebuild GRAPH's count maps when a re-apply left them stale (R8),
under the transaction-manager lock -- recursive, so a lookup from
inside an apply is safe -- and re-checked inside it, so two readers
cannot free each other's maps.  A graph with no manager yet (open,
recovery) repairs unlocked: nothing races there.  The lock serialises
rebuilders and the commit apply, not the device writer, which sets the
flag outside it -- which is why REBUILD-COUNT-INDEXES clears the flag
before its scan rather than after (GH #361)."
  (when (count-indexes-stale-p graph)
    (flet ((repair ()
             (when (count-indexes-stale-p graph)
               (rebuild-count-indexes graph))))
      (let ((tm (and (slot-boundp graph 'transaction-manager)
                     (transaction-manager graph))))
        (if tm
            ;; It writes the maps: past the gate, then the lock (GH
            ;; #10119).  The one read that waits for a checkpoint.
            (with-store-gate (graph)
              (with-transaction-manager-lock (tm) (repair)))
            (repair))))))

(defun %require-count-index (graph class-name slot-name)
  "The COUNT-INDEX on CLASS-NAME.SLOT-NAME -- CLASS-NAME's own or an
ancestor's -- or NIL when declared but not built (a lazy memory graph,
a declaration with no node yet); QUERY-PRECONDITION-ERROR when none is
declared."
  (let* ((slot-names (%normalize-slots slot-name))
         (reg (count-indexes graph))
         (class (find-class class-name nil)))
    (or (and reg
             (or (gethash (cons class-name slot-names) reg)
                 (and class (class-finalized-p class)
                      (loop for c in (cdr (class-precedence-list class))
                            for hit = (gethash (cons (class-name c)
                                                     slot-names)
                                               reg)
                            when hit return hit))))
        (if (some (lambda (s)
                    (and (subtypep class-name
                                   (count-index-spec-owner-name s))
                         (equal (count-index-spec-slot-names s)
                                slot-names)))
                  (%registered-count-index-specs graph))
            nil
            (error 'query-precondition-error
                   :reason (format nil "No count index on ~S.~S in ~S"
                                   class-name slot-name
                                   (graph-name graph)))))))

(defun %require-own-count-index (graph class-name slot-name)
  "Refuse CLASS-NAME when the count index on CLASS-NAME.SLOT-NAME is an
ancestor's: a count carries no type to keep to it (GH #585)."
  (let ((class (find-class class-name nil))
        (slot-names (%normalize-slots slot-name)))
    (when (and class (class-finalized-p class))
      (%refuse-an-ancestors-index
       class-name
       (loop for s in (%registered-count-index-specs graph)
             for owner = (count-index-spec-owner-name s)
             when (and (equal (count-index-spec-slot-names s) slot-names)
                       (subtypep class-name owner))
               collect owner)
       "count index" slot-names))))

(defun %count-query-key (cix value &optional list-p)
  "VALUE -- a value or a component list of at most CIX's arity -- as a
canonical prefix, NIL mapped to +NULL-COMPONENT+; NIL for a full-arity
all-null tuple.  Shares %INDEX-KEY's arity rule exactly: at arity 1
VALUE is CIX's one component as-is, even list-valued; at arity > 1 it is
a list of up to ARITY components.  LIST-P reads VALUE as a component
list at EVERY arity, which is what a :PREFIX is documented to be
(MAP-COUNT-INDEX passes it; COUNT-INDEX-LOOKUP keeps the value rule).
Signals on more than the arity."
  (let* ((arity (length (count-index-slot-names cix)))
         (vals (if (and (= arity 1) (not list-p)) (list value) value)))
    (multiple-value-bind (key any)
        (%canonical-components vals (count-index-canonicalizers cix))
      (when (> (length vals) arity)
        (error 'query-precondition-error
               :reason (format nil "Count index on ~S has arity ~D; got ~D"
                               (count-index-slot-names cix) arity
                               (length vals))))
      (when (or any (< (length vals) arity)) key))))

(defun overlay-count-delta (ov cix depth prefix)
  "What the open transaction's writes add to CIX at DEPTH under PREFIX
\(a canonical component list, NIL for every entry): an EQUAL table,
the components' KEY-HASH-FORM -> (COMPONENTS D-ALL . D-CURRENT), so that
components equal in value are one entry (GH #577); the apply pass's arithmetic
\(APPLY-TX-WRITE-TO-COUNT-INDEXES) run over OVERLAY-WRITES write for
write.  Bounded by the write set (GH #411; spacetime's #361 delta,
made general)."
  (let ((delta (make-hash-table :test 'equal))
        (owner (count-index-owner-name cix)))
    (flet ((bump (node d-all d-current)
             (when (typep node owner)
               (let ((tuple (%count-tuple cix node)))
                 (when (and tuple
                            (every #'key-equal prefix tuple))
                   (let* ((comps (subseq tuple 0 depth))
                          (form (key-hash-form comps))
                          (cell (or (gethash form delta)
                                    (setf (gethash form delta)
                                          (list* comps 0 0)))))
                     (incf (cadr cell) d-all)
                     (incf (cddr cell) d-current)))))))
      (dolist (w (overlay-writes ov) delta)
        ;; The new version arrives, the old one leaves, and a deleted
        ;; new version only leaves.
        (let ((new (node w))
              (old (and (typep w 'tx-update) (old-node w))))
          (unless (or (typep w 'tx-delete) (deleted-p new))
            (bump new 1 (%current-p cix new)))
          (when old
            (bump old -1 (- (%current-p cix old)))))))))

(defun count-index-lookup (graph class-name slot-name tuple)
  "(VALUES ALL CURRENT) for TUPLE -- a full tuple or a leading prefix --
in the count index on CLASS-NAME.SLOT-NAME.  ALL is 0 for an absent
name or an all-null full tuple, and CURRENT is NIL whenever the index
has no CURRENT-P; a declared-but-unbuilt index answers 0 0, having no
map to ask.  Inside an open transaction the pair is what it will
commit: the committed pair plus OVERLAY-COUNT-DELTA (GH #411).  Signals
QUERY-PRECONDITION-ERROR when none is declared.  Trap: live at commit
granularity; a re-apply is repaired by a rebuild first (GH #361).
CLASS-NAME must own the index: a subclass of its owner signals
QUERY-PRECONDITION-ERROR, a count carrying no type (GH #585)."
  (let ((*graph* graph))
    (%count-refresh graph)
    (%require-own-count-index graph class-name slot-name)
    (let ((cix (%require-count-index graph class-name slot-name)))
      (if (null cix)
          (values 0 0)
          ;; An absent name reads NIL for CURRENT on a predicate-free
          ;; index too, so a caller need not know whether the key
          ;; happens to exist to read the pair (GH #361).
          (let ((zero (and (count-index-current-p cix) 0))
                (key (%count-query-key cix tuple))
                (ov (current-overlay graph)))
            (if (null key)
                (values 0 zero)
                (let* ((node (find-in-skip-list
                              (count-index-skip-list cix)
                              (cons (length key) key)))
                       (v (and node (%sn-value node)))
                       (d (and ov (cdr (gethash (key-hash-form key)
                                                (overlay-count-delta
                                                 ov cix (length key)
                                                 key))))))
                  (values (+ (if v (car v) 0) (if d (car d) 0))
                          (and (count-index-current-p cix)
                               (+ (if v (or (cdr v) 0) 0)
                                  (if d (cdr d) 0)))))))))))

(defun map-count-index (fn graph class-name slot-name
                        &key (depth 1) prefix)
  "Call FN with (COMPONENTS ALL CURRENT) for each entry at DEPTH of the
count index on CLASS-NAME.SLOT-NAME whose leading components equal
PREFIX -- a component LIST at every arity, arity 1 included, unlike
COUNT-INDEX-LOOKUP's TUPLE -- in index order, a null component read back
as NIL.  Zero calls for a declared-but-empty index; signals when none is
declared, or on a DEPTH or PREFIX beyond the arity.  Inside an open
transaction the entries are those it will commit: OVERLAY-COUNT-DELTA
adjusts each committed pair, drops one whose ALL falls to 0 and merges
in a new entry at its place in the order (GH #411).  Trap: not an
atomic snapshot, live at commit granularity (GH #361).  CLASS-NAME
must own the index, as in COUNT-INDEX-LOOKUP (GH #585)."
  (let ((*graph* graph))
    (%count-refresh graph)
    (%require-own-count-index graph class-name slot-name)
    (let ((cix (%require-count-index graph class-name slot-name)))
      (when cix
        ;; PREFIX is a component list at every arity (GH #361): the
        ;; arity-1 value rule would wrap ("at") as one component.
        (let ((arity (length (count-index-slot-names cix)))
              (pre (and prefix (%count-query-key cix prefix t))))
          (unless (<= 1 depth arity)
            (error 'query-precondition-error
                   :reason (format nil "Count index on ~S has arity ~D; ~
cannot list depth ~D" (count-index-slot-names cix) arity depth)))
          (when (> (length pre) depth)
            (error 'query-precondition-error
                   :reason (format nil "A :PREFIX of ~D component(s) at ~
depth ~D" (length pre) depth)))
          (unless (and prefix (null pre)) ; all-null full prefix: nothing
            (let* ((lo (cons depth pre))
                   (hi (append (cons depth pre)
                               (make-list (- depth (length pre))
                                          :initial-element +max-sentinel+)))
                   (cur (make-range-cursor (count-index-skip-list cix)
                                           lo hi))
                   (ov (current-overlay graph))
                   ;; GH #411: the transaction's own adjustments, in
                   ;; the map's own order, merged in below.
                   (pending
                     (and ov
                          (let ((out '()))
                            (maphash (lambda (form entry)
                                       (declare (ignore form))
                                       (push entry out))
                                     (overlay-count-delta ov cix depth pre))
                            (sort out #'%index-value-lessp :key #'car)))))
              (labels ((emit (comps all cur)
                         (when (plusp all)
                           (funcall fn (%ix-prefix-out comps depth) all
                                    (and (count-index-current-p cix) cur))))
                       (emit-own-before (comps)
                         ;; Every pending entry sorting before COMPS --
                         ;; all of them when COMPS is NIL -- is a name
                         ;; the transaction introduces.
                         (loop while (and pending
                                          (or (null comps)
                                              (%index-value-lessp
                                               (car (first pending)) comps)))
                               do (let ((e (pop pending)))
                                    (emit (car e) (cadr e) (cddr e))))))
                (loop for node = (cursor-next cur :eoc)
                      until (eql node :eoc)
                      do (let* ((k (rest (%sn-key node)))
                                (v (%sn-value node))
                                (d (progn
                                     (emit-own-before k)
                                     (and pending
                                          (key-equal (car (first pending))
                                                     k)
                                          (cdr (pop pending))))))
                           (emit k (+ (car v) (if d (car d) 0))
                                 (+ (or (cdr v) 0) (if d (cdr d) 0)))))
                (emit-own-before nil)))))))))
