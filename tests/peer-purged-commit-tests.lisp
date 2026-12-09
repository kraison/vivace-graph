;;;; A commit of a node that a sync purged meanwhile (GH #572).
;;;;
;;;; The commit was journaled before its apply failed, and each open then
;;;; replayed it and failed the same way.  On one thread, to fix the order:
;;;; a transaction reads a shipped node, a purge takes it, the transaction
;;;; commits.  The device helpers are peer-vector-tests.lisp's.

(in-package #:graph-db/test)

(def-suite peer-purged-commit-suite
  :description "A device's commit of a node purged under it."
  :in graph-db-suite)

(in-suite peer-purged-commit-suite)

(defun ppc-journal (dir)
  "The commit files in DIR's tx/, which replays them at open."
  (directory (merge-pathnames "tx/*.txn" dir)))

(defun ppc-purged-under (g change)
  "Ship a node to G; in one transaction CHANGE a live copy of it, which
the purge then takes.  => the id, and the condition the commit signalled."
  (let ((id (pv-ship g (gen-id) (pv-data "shipped" 0.5 0.5))))
    (values id
            (handler-case
                (progn
                  (with-transaction ()
                    (funcall change (lookup-vertex id))
                    (graph-db::apply-peer-purge g (list id)))
                  nil)
              (error (c) c)))))

(defun ppc-check (change what)
  "CHANGE of a purged node is refused with nothing journaled, a later
commit works, and the store opens with neither."
  (with-pv-device (g dir)
    (multiple-value-bind (id refusal) (ppc-purged-under g change)
      (is (typep refusal 'stale-revision-error)
          "~A: the commit signalled ~S" what refusal)
      (is (null (ppc-journal dir)) "~A: ~S journaled" what (ppc-journal dir))
      (let ((later (with-transaction ()
                     (id (make-pv-doc :title "later")))))
        (close-graph g :snapshot-p nil)
        (setf g (pv-open #'open-graph dir))
        (let ((*graph* g))
          (is (null (lookup-vertex id)) "~A: the purged node is back" what)
          (is-true (lookup-vertex later) "~A: the later commit is lost"
                   what))))))

(test edit-of-a-purged-node-refused
  (ppc-check (lambda (node)
               (let ((copy (copy node)))
                 (setf (slot-value copy 'title) "edited")
                 (save copy)))
             "edit"))

(test delete-of-a-purged-node-refused
  (ppc-check #'mark-deleted "delete"))

(test node-made-and-deleted-in-one-transaction-commits
  "The one id that may have no head at commit: the transaction's own."
  (with-pv-device (g dir)
    (let ((id nil))
      (finishes
        (with-transaction ()
          (let ((doc (make-pv-doc :title "brief")))
            (setf id (id doc))
            (mark-deleted doc))))
      (let ((node (lookup-vertex id)))
        (is (or (null node) (deleted-p node)))))))
