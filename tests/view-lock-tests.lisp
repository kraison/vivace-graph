;;;; A commit gets the view lock however often other threads read (GH #575).
;;;;
;;;; A commit's view update tried the view's lock without waiting, and slept
;;;; longer after each miss while it held the transaction manager's lock.
;;;; Threads reading the view in a loop kept it out for good.  Everything
;;;; that could hang runs under a time limit.

(in-package #:graph-db/test)

(def-suite view-lock-suite
  :description "A commit against readers of its type's view."
  :in graph-db-suite)

(in-suite view-lock-suite)

(defparameter *vlock-limit* 10
  "Seconds for 20 one-node commits, which take milliseconds alone.")

(defun vlock-view ()
  (def-view vlock-by-age :lessp (g-person :graph-db-integration-test)
    (:map (lambda (p) (yield (slot-value p 'age) nil)))))

(defun vlock-readers (graph count read)
  "COUNT threads that call READ on GRAPH until the returned function is
called, which stops and joins them."
  (let* ((stop nil)
         (threads (loop repeat count
                        collect (bt:make-thread
                                 (lambda ()
                                   (let ((*graph* graph))
                                     (loop until stop
                                           do (ignore-errors
                                               (funcall read)))))
                                 :name "vlock-reader"))))
    (lambda ()
      (setf stop t)
      (mapc #'bt:join-thread threads))))

(defun vlock-commits-p (readers read)
  "Whether 20 one-node commits end in time while READERS threads READ the
view over and over."
  (let ((specs (gethash *integration-graph-name*
                        graph-db::*schema-view-metadata*))
        (finished-p nil))
    (unwind-protect
         (with-temp-directory (dir)
           (let ((g (make-graph *integration-graph-name* (namestring dir)
                                :buffer-pool-size 1000)))
             (unwind-protect
                  (let ((*graph* g))
                    (vlock-view)
                    (with-transaction ()
                      (dotimes (i 5000)
                        (make-g-person :name "r" :age i)))
                    (let ((stop (vlock-readers g readers read)))
                      (unwind-protect
                           (setf finished-p
                                 (nth-value
                                  1 (%sl-finishes-within
                                     *vlock-limit*
                                     (lambda ()
                                       (let ((*graph* g))
                                         (dotimes (i 20)
                                           (with-transaction ()
                                             (make-g-person
                                              :name "w" :age (+ 5000 i)))))))))
                        ;; A reader held off by a commit that hung waits
                        ;; with it.
                        (%sl-finishes-within *vlock-limit* stop))))
               ;; A commit stopped in its wait can hold the graph's lock:
               ;; then only give up the store's slot, for later graphs.
               (cond (finished-p
                      (ignore-errors (close-graph g :snapshot-p nil))
                      (collect-garbage))
                     (t
                      (graph-db::%unregister-open-store g))))))
      (setf (gethash *integration-graph-name*
                     graph-db::*schema-view-metadata*)
            specs))
    finished-p))

(test commits-get-past-readers-by-key
  "A lookup by key holds the lock briefly, and did not keep a commit out.
A commit that waits holds off new readers, so a reader that took the lock
a second time while it held it would hang them both."
  (is-true (vlock-commits-p 8 (lambda ()
                                (invoke-graph-view 'g-person 'vlock-by-age
                                                   :key (random 5000))))
           "20 commits against 8 readers by key took over ~D s"
           *vlock-limit*))

(test commits-get-past-paging-readers
  "With :COUNT a walk looks at each node while it holds the lock.  Two
such readers kept a commit out for over a minute."
  (is-true (vlock-commits-p 2 (lambda ()
                                (map-view (lambda (key id value)
                                            (declare (ignore key id value)))
                                          'g-person 'vlock-by-age
                                          :count 10)))
           "20 commits against 2 paging readers took over ~D s"
           *vlock-limit*))
