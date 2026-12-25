;;;; GRAPH-STATS on each backend: each write a commit applies counts
;;;; toward the write rate (GH #641), and the node counts answer on a
;;;; memory graph too (GH #642).  A device's pull, the other way a write
;;;; is applied, is tested in peer-merge-apply-tests.lisp.

(in-package #:graph-db/test)

(def-suite graph-stats-suite
  :description "GRAPH-STATS's write count and node counts, each backend."
  :in graph-db-suite)

(in-suite graph-stats-suite)

;; Its own graph name, cleared first so a reload registers the types
;; once (type-id-width-tests).
(eval-when (:load-toplevel :execute)
  (setf (gethash :wc-graph *schema-node-metadata*) nil))

(def-vertex wc-thing () ((name :type string)) :wc-graph)
(def-edge wc-link () () :wc-graph)

(defmacro with-wc-graph ((g kind) &body body)
  "A fresh graph of KIND, :DISK or :MEMORY, bound to G and *GRAPH*."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,g (ecase ,kind
                   (:disk (make-graph :wc-graph (namestring ,dir)
                                      :buffer-pool-size 1000))
                   (:memory (graph-db::make-memory-graph
                             :wc-graph (namestring ,dir))))))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defun %wc-added (g thunk)
  "How many writes G counted while THUNK ran."
  (let ((before (graph-db::write-sample-counter g)))
    (funcall thunk)
    (- (graph-db::write-sample-counter g) before)))

(defun %wc-check-writes (g)
  "Each kind of write G commits counts once, and enough of them show a
rate in GRAPH-STATS."
  (let ((a (with-transaction () (make-wc-thing :name "a")))
        (b (with-transaction () (make-wc-thing :name "b"))))
    (is (= 1 (%wc-added g (lambda ()
                            (with-transaction ()
                              (make-wc-thing :name "c")))))
        "a vertex made")
    (is (= 1 (%wc-added g (lambda ()
                            (with-transaction ()
                              (make-wc-link :from a :to b)))))
        "an edge made")
    (is (= 1 (%wc-added g (lambda ()
                            (with-transaction ()
                              (let ((c (copy (lookup-vertex (id a)))))
                                (setf (slot-value c 'name) "a2")
                                (save c))))))
        "a vertex updated")
    (let ((lone (with-transaction () (make-wc-thing :name "lone"))))
      (is (= 1 (%wc-added g (lambda ()
                              (with-transaction ()
                                (mark-deleted (lookup-vertex (id lone)))))))
          "a vertex deleted"))
    (with-transaction ()
      (dotimes (i (* 2 graph-db::+stats-sample+))
        (make-wc-thing :name (format nil "n~D" i))))
    (is (plusp (cdr (assoc :avg-writes-per-second
                           (graph-db:graph-stats :graph g))))
        "GRAPH-STATS shows a write rate")))

(test a-commit-counts-its-writes
  "A commit to an on-disk store counts each write it applies."
  (with-wc-graph (g :disk)
    (%wc-check-writes g)))

(test a-memory-graph-commit-counts-its-writes
  "A commit to a memory graph counts each write it applies."
  (with-wc-graph (g :memory)
    (%wc-check-writes g)))

(defun %wc-check-counts (g)
  "GRAPH-STATS counts G's vertices and edges."
  (with-transaction ()
    (let ((a (make-wc-thing :name "a"))
          (b (make-wc-thing :name "b")))
      (make-wc-thing :name "c")
      (make-wc-link :from a :to b)))
  (let ((stats (graph-db:graph-stats :graph g)))
    (is (eql 3 (cdr (assoc :vertex-count stats))))
    (is (eql 1 (cdr (assoc :edge-count stats))))))

(test graph-stats-counts-nodes-on-disk
  "GRAPH-STATS counts an on-disk store's vertices and edges."
  (with-wc-graph (g :disk)
    (%wc-check-counts g)))

(test graph-stats-counts-nodes-in-memory
  "GRAPH-STATS counts a memory graph's vertices and edges (GH #642)."
  (with-wc-graph (g :memory)
    (%wc-check-counts g)))

;;; --- How the manager lock was got (GH #10056) ------------------------------

(test graph-stats-shows-how-the-manager-lock-was-got
  "Two counts, of the times it was not free: got by trying, and by
sleeping.  A thread that may not try sleeps on a lock that is held."
  (with-wc-graph (g :disk)
    (let* ((tm (graph-db::transaction-manager g))
           (stat (lambda (key)
                   (cdr (assoc key (graph-db:graph-stats :graph g)))))
           (sleeps (funcall stat :manager-lock-sleeps))
           (asked nil))
      (is (eql 0 (funcall stat :manager-lock-tries)))
      (is (eql 0 sleeps))
      (is (eql 0 (funcall stat :manager-lock-lapsed))
          "a reservation that was not taken up in time")
      (is (eql 0 (funcall stat :manager-lock-handed))
          "kept for a sleeper that was passed too often (GH #10063)")
      #+sbcl
      (let ((thread nil))
        (graph-db::with-transaction-manager-lock (tm)
          (setf thread
                (bt:make-thread
                 (lambda ()
                   (let ((graph-db:*lock-tries* 0))
                     (setf asked t)
                     (graph-db::with-transaction-manager-lock (tm) t)))))
          (loop repeat 500
                until (and asked
                           (< sleeps (funcall stat :manager-lock-sleeps)))
                do (sleep 0.01)))
        (bt:join-thread thread)
        (is (= (1+ sleeps) (funcall stat :manager-lock-sleeps)))
        (is (eql 0 (funcall stat :manager-lock-tries)))))))
