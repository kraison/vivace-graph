;;;; tests/replicated-apply-tests.lisp -- what a slave does with a
;;;; transaction the master sends (GH #504).  The transport itself is
;;;; tested by tests/replication/, in two processes; this is the step
;;;; after it, in one.

(in-package #:graph-db/test)

(def-suite replicated-apply-suite
  :description "A slave's apply of a transaction from its master."
  :in graph-db-suite)

(in-suite replicated-apply-suite)

;;; The schema is count-index-tests': IX-CLAIM, whose count indexes
;;; show a write applied twice.

(defun %ra-logged-writes (path)
  "Commit one IX-CLAIM in a store at PATH, keep its log file, close
the store.  => the file."
  ;; A master of the files' engine: it keeps a log file for each
  ;; commit (GH #10077, #10078).
  (let ((g (let ((graph-db::*commits-to-files-p* t))
             (make-graph *ix-graph-name* path :buffer-pool-size 1000
                         :master-p t :replication-port 0
                         :replication-key "k"))))
    (unwind-protect
         (let ((*graph* g)
               (graph-db::*delete-committed-transaction-files* nil))
           (with-transaction ()
             (make-ix-claim :ns "ops" :key "e1" :rel "at")))
      (close-graph g :snapshot-p nil))
    (let ((files (directory
                  (merge-pathnames
                   "*.committed"
                   (graph-db::persistent-transaction-directory g)))))
      (assert (= 1 (length files)))
      (first files))))

(defun %ra-from-master (g file id)
  "The transaction in FILE as the slave G receives it, under ID."
  (let ((*graph* g))
    (make-instance 'graph-db::replicated-transaction
                   :graph g
                   :transaction-id id
                   :writes (graph-db::writes
                            (graph-db::load-tx-file file)))))

(defun %ra-state (g)
  "What a second apply would change: the claims, their count, and the
highest transaction id G has applied."
  (list (length (map-vertices #'identity g :collect-p t
                                           :vertex-type 'ix-claim))
        (%count-of g '(rel) "at")
        (graph-db::load-highest-transaction-id g)))

(test a-transaction-sent-twice-is-applied-once
  "GH #504: a master that commits while a slave catches up sends that
transaction from its log and again from the session's mailbox.  The
slave applies the first and drops the second: one claim, counted once,
the highest id where the first apply left it."
  (with-temp-directory (master-dir)
    (with-temp-directory (slave-dir)
      (let ((file (%ra-logged-writes (namestring master-dir)))
            (g (make-graph *ix-graph-name* (namestring slave-dir)
                           :buffer-pool-size 1000)))
        (unwind-protect
             (let* ((*graph* g)
                    (id (1+ (graph-db::load-highest-transaction-id g))))
               (is-true (graph-db::apply-replicated-transaction
                         (%ra-from-master g file id) g)
                        "the first copy is applied")
               (let ((once (%ra-state g)))
                 (is (equal (list 1 '(1 nil) id) once))
                 (is-false (graph-db::apply-replicated-transaction
                            (%ra-from-master g file id) g)
                           "the second copy is dropped")
                 (is (equal once (%ra-state g)))))
          (close-graph g :snapshot-p nil)
          (collect-garbage))))))

(test a-later-transaction-is-still-applied
  "GH #504: only what the slave has applied is dropped.  The next id
goes through."
  (with-temp-directory (master-dir)
    (with-temp-directory (slave-dir)
      (let ((file (%ra-logged-writes (namestring master-dir)))
            (g (make-graph *ix-graph-name* (namestring slave-dir)
                           :buffer-pool-size 1000)))
        (unwind-protect
             (let ((*graph* g))
               ;; A commit of the slave's own store moves its highest
               ;; id; the master's transaction arrives above it.
               (with-transaction ()
                 (make-ix-claim :ns "dev" :key "e9" :rel "near"))
               (let ((id (1+ (graph-db::load-highest-transaction-id g))))
                 (is-true (graph-db::apply-replicated-transaction
                           (%ra-from-master g file id) g))
                 (is (equal (list 2 '(1 nil) id) (%ra-state g)))))
          (close-graph g :snapshot-p nil)
          (collect-garbage))))))
