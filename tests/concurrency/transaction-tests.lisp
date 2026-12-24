;;;; CONCURRENT-TRANSACTION-SUITE
;;;;
;;;; Tests the ACID transaction layer under concurrent load:
;;;;   - no lost insertions
;;;;   - no lost updates (the classic lost-update / read-modify-write test)
;;;;   - readers never error during concurrent writes
;;;;   - retry-to-exclusive-lock fallback still commits all updates

(in-package #:graph-db/concurrency-test)

(def-suite concurrent-transaction-suite
  :description "Transaction-layer correctness under concurrent load."
  :in concurrency-suite)

(in-suite concurrent-transaction-suite)

;;; ---------------------------------------------------------------------------
;;; Test 1: no inserted vertex is lost
;;; ---------------------------------------------------------------------------

(test concurrent-inserts-complete
  "N threads × M inserts: all N×M vertices must be present after all joins."
  (let* ((n   *thread-count*)
         (m   25))
    (with-conc-graph (g)
      (run-threads n
                   (lambda (i)
                     (declare (ignore i))
                     (dotimes (_ m)
                       (with-transaction ()
                         (make-c-item :value (random 10000))))))
      (is (= (* n m)
             (length (map-vertices #'identity g
                                   :collect-p t
                                   :vertex-type 'c-item)))
          "Expected ~D vertices; found ~D" (* n m)
          (length (map-vertices #'identity g
                                :collect-p t
                                :vertex-type 'c-item))))))

;;; ---------------------------------------------------------------------------
;;; Test 2: no lost updates (read-modify-write under contention)
;;;
;;; N threads each increment a shared counter exactly once inside
;;; with-transaction.  Conflicting transactions retry automatically.  The
;;; final value must equal N — any shortfall is a lost update.
;;; ---------------------------------------------------------------------------

(test lost-update-prevention
  "N threads each increment a shared counter once; final value must equal N."
  (with-conc-graph (g)
    (let (counter-id)
      (with-transaction ()
        (setq counter-id (id (make-c-item :value 0))))
      (run-threads *thread-count*
                   (lambda (i)
                     (declare (ignore i))
                     (with-transaction ()
                       (let* ((item (copy (lookup-vertex counter-id)))
                              (old  (slot-value item 'value)))
                         (setf (slot-value item 'value) (1+ old))
                         (save item)))))
      (is (= *thread-count*
             (slot-value (lookup-vertex counter-id) 'value))
          "Expected counter=~D (no lost updates); got ~D"
          *thread-count*
          (slot-value (lookup-vertex counter-id) 'value)))))

;;; ---------------------------------------------------------------------------
;;; Test 3: concurrent readers never error during writes
;;; ---------------------------------------------------------------------------

(test concurrent-readers-never-error
  "Reader threads calling map-vertices must not error while writers insert."
  (with-conc-graph (g)
    (let* ((n       *thread-count*)
           (writes  10)
           (reads   50))
      ;; Pre-populate so readers have something to scan from the start.
      (with-transaction ()
        (dotimes (i 5) (make-c-item :value i)))
      ;; N writers + N readers run concurrently.
      (run-threads (* 2 n)
                   (lambda (i)
                     (if (< i n)
                         ;; Writer
                         (dotimes (_ writes)
                           (with-transaction ()
                             (make-c-item :value (random 1000))))
                         ;; Reader — just must not error
                         (dotimes (_ reads)
                           (map-vertices #'identity g
                                         :collect-p nil
                                         :vertex-type 'c-item)))))
      ;; Reaching here without error is the pass condition.
      (pass))))

;;; ---------------------------------------------------------------------------
;;; Test 4: retry-to-exclusive-lock fallback still commits every update
;;;
;;; By reducing *maximum-transaction-attempts* to 2 we force the exclusive-lock
;;; fallback to fire quickly under contention, and verify it still produces the
;;; correct final value.
;;; ---------------------------------------------------------------------------

(test transaction-retry-fallback-commits-all
  "With a very low retry limit the exclusive-lock fallback must commit all N updates."
  (with-conc-graph (g)
    (let ((*maximum-transaction-attempts* 2)
          counter-id)
      (with-transaction ()
        (setq counter-id (id (make-c-item :value 0))))
      (run-threads *thread-count*
                   (lambda (i)
                     (declare (ignore i))
                     (with-transaction ()
                       (let* ((item (copy (lookup-vertex counter-id)))
                              (old  (slot-value item 'value)))
                         (setf (slot-value item 'value) (1+ old))
                         (save item)))))
      (is (= *thread-count*
             (slot-value (lookup-vertex counter-id) 'value))
          "With retry-fallback: expected ~D, got ~D"
          *thread-count*
          (slot-value (lookup-vertex counter-id) 'value)))))

;;; ---------------------------------------------------------------------------
;;; Test 5: transaction conflict storm
;;;
;;; N threads each increment the same counter K times under with-transaction.
;;; Every increment must eventually succeed (via retry or exclusive-lock
;;; fallback) so the final value equals N×K despite high contention.
;;; ---------------------------------------------------------------------------

(test transaction-conflict-storm
  "All N threads compete to increment the same counter K times; every
update must eventually commit; final value must equal N×K."
  (let* ((n *thread-count*)
         (k 5))
    (with-conc-graph (g)
      (let (counter-id)
        (with-transaction ()
          (setq counter-id (id (make-c-item :value 0))))
        (run-threads n
                     (lambda (i)
                       (declare (ignore i))
                       (dotimes (_ k)
                         (with-transaction ()
                           (let* ((item (copy (lookup-vertex counter-id)))
                                  (old  (slot-value item 'value)))
                             (setf (slot-value item 'value) (1+ old))
                             (save item))))))
        (is (= (* n k)
               (slot-value (lookup-vertex counter-id) 'value))
            "Expected counter=~D (~D threads × ~D increments); got ~D"
            (* n k) n k
            (slot-value (lookup-vertex counter-id) 'value))))))

;;; ---------------------------------------------------------------------------
;;; The manager lock is tried before a sleep (GH #10056)
;;; ---------------------------------------------------------------------------

(defmacro with-processors-online ((count) &body body)
  "BODY with every thread taking the machine to have COUNT processors."
  (let ((old (gensym "OLD")))
    `(let ((,old graph-db::*processors-online*))
       (unwind-protect
            (progn (setf graph-db::*processors-online* ,count)
                   ,@body)
         (setf graph-db::*processors-online* ,old)))))

(defun edit-own-item (id value)
  (with-transaction ()
    (let ((item (copy (lookup-vertex id))))
      (setf (slot-value item 'value) value)
      (save item))))

#+sbcl
(test commits-of-many-writers-take-the-lock-by-trying
  "Each writer edits an item of its own, so nothing but the lock makes one
wait for another."
  (with-processors-online (8)
    (with-conc-graph (g)
      (let ((ids (loop repeat 8
                       collect (with-transaction ()
                                 (id (make-c-item :value 0)))))
            (lock (graph-db::lock (graph-db::transaction-manager g)))
            (tries 0))
        (run-threads 8 (lambda (i)
                         (dotimes (k 200)
                           (edit-own-item (nth i ids) (1+ k)))))
        (is (equal (make-list 8 :initial-element 200)
                   (loop for id in ids
                         collect (slot-value (lookup-vertex id) 'value))))
        (is (< tries (graph-db::tried-lock-tries lock)))
        (is (eql (graph-db::tried-lock-tries lock)
                 (cdr (assoc :manager-lock-tries
                             (graph-db:graph-stats :graph g))))
            "GRAPH-STATS shows it")))))

#+sbcl
(test a-sleeper-gets-the-manager-lock
  "Two writers that try for the lock do not keep out one that only sleeps
on it."
  (with-processors-online (3)
    (with-conc-graph (g)
      (let ((ids (loop repeat 3
                       collect (with-transaction ()
                                 (id (make-c-item :value 0)))))
            (stop nil)
            (slept nil))
        (run-threads 3 (lambda (i)
                         (if (< i 2)
                             (loop for k from 1
                                   until stop
                                   do (edit-own-item (nth i ids) k))
                             (unwind-protect
                                  (let ((graph-db::*lock-tries* 0))
                                    (sleep 0.2)
                                    (edit-own-item (nth i ids) 1)
                                    (setf slept t))
                               (setf stop t))))
                     :timeout 10)
        (is-true slept)
        (is (= 1 (slot-value (lookup-vertex (third ids)) 'value)))))))

#+sbcl
(test a-time-limit-leaves-the-manager-lock-free
  "The limit runs out while a thread tries for the manager lock, sleeps on
it, or holds it."
  (with-processors-online (8)
    (with-conc-graph (g)
      (let* ((tm (graph-db::transaction-manager g))
             (lock (graph-db::lock tm))
             (held 0))
        (run-threads 4 (lambda (i)
                         (declare (ignore i))
                         (dotimes (k 500)
                           (handler-case
                               (sb-ext:with-timeout 0.0005
                                 (graph-db::with-transaction-manager-lock (tm)
                                   (incf held)
                                   (dotimes (spin 20000)
                                     (sb-ext:spin-loop-hint))))
                             (sb-ext:timeout () nil)))))
        (is (plusp held))
        (is (null (sb-thread:mutex-owner (graph-db::tried-lock-mutex lock))))
        (is (zerop (car (graph-db::tried-lock-trying lock))))
        (finishes (with-transaction () (make-c-item :value 1)))))))
