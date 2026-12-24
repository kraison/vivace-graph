;;;; Capstone: close a populated graph and reopen it from disk, verifying that
;;;; data, slot values, adjacency and type information survive the round trip.
;;;; This exercises the full on-disk stack end to end (heap, vertex/edge
;;;; tables, ve indexes, type index, schema.dat) and the mmap file-mode fix
;;;; that makes reopening possible at all.
;;;;
;;;; Reuses the g-person / g-knows schema from graph-tests.lisp.

(in-package #:graph-db/test)

(def-suite reopen-suite
  :description "close-graph then open-graph preserves data."
  :in graph-db-suite)

(in-suite reopen-suite)

(test reopen-preserves-data-and-adjacency
  (with-temp-directory (dir)
    (let ((path (namestring dir))
          aid bid)
      ;; --- populate, then close ---
      (let ((g (make-graph *integration-graph-name* path :buffer-pool-size 1000)))
        (let ((*graph* g))
          (with-transaction ()
            (let ((a (make-g-person :name "Persist" :age 7))
                  (b (make-g-person :name "Other")))
              (setq aid (id a) bid (id b))
              (make-g-knows :from a :to b :weight 3.0)))
          (close-graph g :snapshot-p nil)))
      ;; --- reopen the same directory ---
      (let ((g2 (open-graph *integration-graph-name* path)))
        (unwind-protect
             (let ((*graph* g2))
               ;; vertex + slot values survived
               (let ((a (lookup-vertex aid)))
                 (is-true a)
                 (is (string= "Persist" (slot-value a 'name)))
                 (is (= 7 (slot-value a 'age)))
                 ;; adjacency (ve index) survived, with endpoints + weight
                 (let ((outs (outgoing-edges a)))
                   (is (= 1 (length outs)))
                   (is (equalp bid (to (first outs))))
                   (is (= 3.0 (weight (first outs))))))
               ;; type information survived: typed lookup and type query work
               (is-true (lookup-g-person aid))
               (is (= 2 (length (map-vertices #'identity g2 :collect-p t
                                                       :vertex-type 'g-person)))))
          (close-graph g2 :snapshot-p nil)
          (collect-garbage))))))

(test reopen-after-snapshot-close
  "A snapshotting (default) close also reopens cleanly."
  (with-temp-directory (dir)
    (let ((path (namestring dir)) id)
      (let ((g (make-graph *integration-graph-name* path :buffer-pool-size 1000)))
        (let ((*graph* g))
          (with-transaction ()
            (setq id (id (make-g-person :name "Snapshotted"))))
          (close-graph g)))              ; snapshot-p t (default)
      (let ((g2 (open-graph *integration-graph-name* path)))
        (unwind-protect
             (let ((*graph* g2))
               (is (string= "Snapshotted" (slot-value (lookup-vertex id) 'name))))
          (close-graph g2 :snapshot-p nil)
          (collect-garbage))))))

(test schema-class-locks-restored-on-reopen
  "Regression for issue #32: after open-graph, the per-class rw-locks are rebuilt
(schema-class-locks is not nil) and new nodes can be created post-reopen.
Nothing takes the locks (GH #503), but the table must exist.  Locks are not
persisted; restore-schema-locks recreates them from the restored types."
  (with-temp-directory (dir)
    (let ((path (namestring dir)) id)
      (let ((g (make-graph *integration-graph-name* path :buffer-pool-size 1000)))
        (let ((*graph* g))
          (with-transaction () (setq id (id (make-g-person :name "Before")))))
        (close-graph g :snapshot-p nil))
      (let ((g2 (open-graph *integration-graph-name* path)))
        (unwind-protect
             (let ((*graph* g2))
               (is-true (graph-db::schema-class-locks (graph-db::schema g2))
                        "schema-class-locks must be rebuilt (non-nil) after reopen")
               (is-true (gethash 'g-person
                                 (graph-db::schema-class-locks (graph-db::schema g2)))
                        "the restored g-person class must have a lock")
               ;; practical effect: creating a node post-reopen needs the class lock
               (with-transaction () (make-g-person :name "After"))
               (is (= 2 (length (map-vertices #'identity g2 :collect-p t
                                                        :vertex-type 'g-person)))
                   "a new node can be created after reopen")
               (is-true (lookup-vertex id) "pre-existing data intact"))
          (ignore-errors (close-graph g2 :snapshot-p nil))
          (collect-garbage))))))

;;; ---------------------------------------------------------------------------
;;; GH #90: :EPHEMERAL slots are live in memory and are NOT persisted
;;; ---------------------------------------------------------------------------

(def-vertex eph-node ()
  ((label :type string)
   (scratch :ephemeral t :initform nil))
  :graph-db-integration-test)

(test ephemeral-slot-is-live-but-not-persisted
  "GH #90: :EPHEMERAL T had no effect -- such a slot was categorized persistent
and written to disk like any other, because COMPUTE-EFFECTIVE-SLOT-DEFINITION
tested the freshly-built EFFECTIVE slot (whose PERSISTENT is always T from its
initform) instead of the DIRECT slots.

The user-visible contract, which is what this pins: the slot behaves like an
ordinary CLOS slot while the node is live, and its value is absent after a
reopen because it was never written."
  (with-temp-directory (dir)
    (let ((path (namestring dir))
          (nid nil))
      (let ((g (make-graph *integration-graph-name* path :buffer-pool-size 1000)))
        (let ((*graph* g))
          (with-transaction ()
            (let ((n (make-eph-node :label "keep")))
              (setq nid (id n))
              ;; Live: ordinary CLOS storage, read back exactly.
              (setf (slot-value n 'scratch) :in-memory-only)
              (is (eq :in-memory-only (slot-value n 'scratch))
                  "an ephemeral slot must hold its value while the node is live")))
          ;; Still live after the transaction, via a fresh lookup in this session.
          (let ((n (lookup-vertex nid)))
            (is (string= "keep" (slot-value n 'label))
                "the persistent slot must be unaffected"))
          (close-graph g :snapshot-p nil)))
      (let ((g2 (open-graph *integration-graph-name* path)))
        (unwind-protect
             (let ((*graph* g2))
               (let ((n (lookup-vertex nid)))
                 (is-true n)
                 (is (string= "keep" (slot-value n 'label))
                     "the persistent slot must survive the reopen")
                 ;; The whole point: nothing was written, so it comes back at
                 ;; its initform rather than :IN-MEMORY-ONLY.
                 (is (null (slot-value n 'scratch))
                     "the ephemeral slot was PERSISTED -- it came back as ~S"
                     (slot-value n 'scratch))))
          (close-graph g2 :snapshot-p nil)
          (collect-garbage))))))

(defun %reopen-locks-during-a-schema-save (g)
  "The live schema's lock and class locks, read while SAVE-SCHEMA has
schema.dat's bytes written and is about to rename them into place."
  (let ((schema (graph-db::schema g))
        (rename (fdefinition 'graph-db::%posix-rename))
        (seen nil))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::%posix-rename)
                 (lambda (&rest args)
                   (setf seen (list (graph-db::schema-lock schema)
                                    (graph-db::schema-class-locks schema)))
                   (apply rename args)))
           (graph-db::save-schema schema g))
      (setf (fdefinition 'graph-db::%posix-rename) rename))
    seen))

(test a-schema-save-leaves-the-live-schema-its-locks
  "Another thread may need the schema's lock while schema.dat is written,
so the save clears them in what it writes, not in the live schema; on
both backends (GH #10049)."
  (dolist (make (list (lambda (path)
                        (make-graph *integration-graph-name* path
                                    :buffer-pool-size 1000))
                      (lambda (path)
                        (graph-db::make-memory-graph
                         *integration-graph-name* path))))
    (with-temp-directory (dir)
      (let ((g (funcall make (namestring dir))))
        (unwind-protect
             (let ((*graph* g))
               (with-transaction () (make-g-person :name "typed"))
               (destructuring-bind (lock class-locks)
                   (%reopen-locks-during-a-schema-save g)
                 (is-true lock)
                 (is-true class-locks))
               (let ((stored (cl-store:restore
                              (format nil "~A/schema.dat"
                                      (graph-db::location g)))))
                 (is (null (graph-db::schema-lock stored)))
                 (is (null (graph-db::schema-class-locks stored)))
                 (is-true (graph-db::lookup-node-type-by-name
                           'g-person :vertex :graph g))
                 (is (= (hash-table-count
                         (graph-db::schema-type-table stored))
                        (hash-table-count
                         (graph-db::schema-type-table
                          (graph-db::schema g)))))))
          (close-graph g :snapshot-p nil)
          (collect-garbage))))))
