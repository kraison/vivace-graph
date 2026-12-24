;;;; tests/tried-lock-tests.lisp -- a recursive lock that is tried before
;;;; a sleep (tried-lock.lisp, GH #10056).  The trying is SBCL's alone;
;;;; elsewhere it is the plain recursive lock, and the first three tests
;;;; hold for that too.

(in-package #:graph-db/test)

(def-suite tried-lock-suite
  :description "The lock the transaction manager is taken with."
  :in graph-db-suite)

(in-suite tried-lock-suite)

(defun %tl-threads (count function &key (timeout 30))
  "Call FUNCTION with 0 to COUNT - 1, each in a thread of its own.  => T
when all are back within TIMEOUT seconds."
  (let ((done (bt:make-semaphore)))
    (dotimes (i count)
      (let ((i i))
        (bt:make-thread (lambda ()
                          (unwind-protect (funcall function i)
                            (bt:signal-semaphore done)))
                        :name "tried-lock test")))
    (loop repeat count
          always (bt:wait-on-semaphore done :timeout timeout))))

(defun %tl-free-p (lock)
  "Can another thread take LOCK within a second?"
  (let ((got nil))
    (and (%tl-threads 1 (lambda (i)
                          (declare (ignore i))
                          (graph-db::with-tried-lock (lock)
                            (setf got t)))
                      :timeout 1)
         got)))

(defmacro %tl-with ((&rest settings) &body body)
  "BODY with each global of SETTINGS, (VARIABLE VALUE), set for every
thread, and put back."
  (let ((old (gensym "OLD")))
    `(let ((,old (list ,@(mapcar #'first settings))))
       (unwind-protect
            (progn (setf ,@(loop for (variable value) in settings
                                 collect variable collect value))
                   ,@body)
         (setf ,@(loop for (variable) in settings
                       for i from 0
                       collect variable collect `(nth ,i ,old)))))))

(test a-tried-lock-excludes
  (let ((lock (graph-db::make-tried-lock "test"))
        (x 0))
    (is-true (%tl-threads 8 (lambda (i)
                              (declare (ignore i))
                              (dotimes (k 2000)
                                (graph-db::with-tried-lock (lock)
                                  (setf x (1+ x)))))))
    (is (= 16000 x))))

(test a-tried-lock-is-recursive
  (let ((lock (graph-db::make-tried-lock "test")))
    (is (eq :inner
            (graph-db::with-tried-lock (lock)
              (prog1 (graph-db::with-tried-lock (lock) :inner)
                (is-false (%tl-free-p lock)
                          "the inner release leaves it held")))))
    (is-true (%tl-free-p lock))))

(test a-tried-lock-is-free-after-any-way-out
  (let ((lock (graph-db::make-tried-lock "test")))
    (signals simple-error
      (graph-db::with-tried-lock (lock) (error "out")))
    (is-true (%tl-free-p lock) "after an error")
    (is (eq :thrown (catch '%tl-out
                      (graph-db::with-tried-lock (lock)
                        (throw '%tl-out :thrown)))))
    (is-true (%tl-free-p lock) "after a throw")))

#+sbcl
(defun %tl-contend (lock holds takes)
  "One thread holds LOCK HOLDS times for about 50 us each, while another
takes it TAKES times."
  (%tl-threads 2 (lambda (i)
                   (if (zerop i)
                       (dotimes (k holds)
                         (graph-db::with-tried-lock (lock)
                           (let ((end (+ (get-internal-real-time) 1)))
                             (declare (ignorable end))
                             (dotimes (spin 20000) (sb-ext:spin-loop-hint)))))
                       (dotimes (k takes)
                         (graph-db::with-tried-lock (lock) k))))))

#+sbcl
(test a-free-lock-is-got-by-trying
  (%tl-with ((graph-db::*processors-online* 8))
    (let* ((lock (graph-db::make-tried-lock "test"))
           (tries (graph-db::tried-lock-tries lock)))
      (is-true (%tl-contend lock 200 200))
      (is (< tries (graph-db::tried-lock-tries lock))))))

#+sbcl
(test nobody-tries-when-the-waiters-fill-the-processors
  (%tl-with ((graph-db::*processors-online* 1))
    (let* ((lock (graph-db::make-tried-lock "test"))
           (tries (graph-db::tried-lock-tries lock))
           (sleeps (graph-db::tried-lock-sleeps lock)))
      (is-true (%tl-contend lock 500 500))
      (is (= tries (graph-db::tried-lock-tries lock)))
      (is (< sleeps (graph-db::tried-lock-sleeps lock))))))

#+sbcl
(test no-tries-means-the-plain-lock
  (%tl-with ((graph-db::*processors-online* 8)
             (graph-db::*lock-tries* 0))
    (let* ((lock (graph-db::make-tried-lock "test"))
           (tries (graph-db::tried-lock-tries lock))
           (sleeps (graph-db::tried-lock-sleeps lock)))
      (is-true (%tl-contend lock 200 200))
      (is (= tries (graph-db::tried-lock-tries lock)))
      (is (< sleeps (graph-db::tried-lock-sleeps lock))))))

#+sbcl
(defun %tl-most-trying (lock threads)
  "THREADS threads contend for LOCK.  => the most that were seen trying
at one moment, by a thread that only looks."
  (let ((most 0) (stop nil))
    (%tl-threads
     (1+ threads)
     (lambda (i)
       (if (zerop i)
           (loop until stop
                 do (setf most (max most
                                    (car (graph-db::tried-lock-trying
                                          lock)))))
           (unwind-protect
                (dotimes (k 300)
                  (graph-db::with-tried-lock (lock)
                    (dotimes (spin 20000) (sb-ext:spin-loop-hint))))
             (when (= i threads) (sleep 0.2) (setf stop t))))))
    most))

#+sbcl
(test no-more-threads-try-at-a-time-than-lock-triers
  "With more of them trying, 16 writers on a machine with no free core
were slower than with the plain lock (GH #10056)."
  (%tl-with ((graph-db::*processors-online* 8))
    (%tl-with ((graph-db::*lock-triers* 1))
      (let* ((lock (graph-db::make-tried-lock "test"))
             (tries (graph-db::tried-lock-tries lock)))
        (is (= 1 (%tl-most-trying lock 6)))
        (is (< tries (graph-db::tried-lock-tries lock)))))
    (%tl-with ((graph-db::*lock-triers* 3))
      (is (<= 2 (%tl-most-trying (graph-db::make-tried-lock "test") 6) 3)))
    (%tl-with ((graph-db::*lock-triers* 0))
      (let ((lock (graph-db::make-tried-lock "test")))
        (is (= 0 (%tl-most-trying lock 6)))
        (is (= 0 (graph-db::tried-lock-tries lock)))
        (is (plusp (graph-db::tried-lock-sleeps lock)))))))

(test the-lock-settings-are-exported
  "An application sets them for its machine (GH #10056)."
  (dolist (name '("*LOCK-TRIES*" "*LOCK-TRIERS*"))
    (is (eq :external (nth-value 1 (find-symbol name :graph-db)))
        "~A" name)))

#+sbcl
(test the-default-is-two-threads-trying
  (is (eql 2 graph-db::*lock-triers*)))

#+sbcl
(test a-time-limit-never-leaves-a-tried-lock-held
  "The limit can run out while the thread tries, sleeps, or holds."
  (%tl-with ((graph-db::*processors-online* 8))
    (let ((lock (graph-db::make-tried-lock "test"))
          (stop nil)
          (taken 0))
      (is-true
       (%tl-threads
        2 (lambda (i)
            (if (zerop i)
                (loop until stop
                      do (graph-db::with-tried-lock (lock)
                           (dotimes (spin 20000) (sb-ext:spin-loop-hint))))
                (unwind-protect
                     (dotimes (k 2000)
                       (handler-case
                           (sb-ext:with-timeout 0.0005
                             (graph-db::with-tried-lock (lock)
                               (incf taken)))
                         (sb-ext:timeout () nil)))
                  (setf stop t))))))
      (is (plusp taken))
      (is (null (sb-thread:mutex-owner (graph-db::tried-lock-mutex lock))))
      (is (zerop (car (graph-db::tried-lock-trying lock)))
          "a thread that left while it tried is not counted")
      (is-true (%tl-free-p lock)))))
