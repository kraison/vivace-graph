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
  "Eight threads start together and each reads, waits and writes: with no
lock, updates are lost."
  (let ((lock (graph-db::make-tried-lock "test"))
        (gate (bt:make-semaphore))
        (x 0))
    (flet ((work (i)
             (declare (ignore i))
             (bt:wait-on-semaphore gate)
             (dotimes (k 2000)
               (graph-db::with-tried-lock (lock)
                 (let ((seen x))
                   (dotimes (wait 20) (setf seen (+ seen 0)))
                   (setf x (1+ seen)))))))
      (let ((threads (loop for i below 8
                           collect (let ((i i))
                                     (bt:make-thread (lambda () (work i)))))))
        (sleep 0.1)
        (bt:signal-semaphore gate :count 8)
        (mapc #'bt:join-thread threads)))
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
(defun %tl-contend (lock)
  "One thread holds LOCK until another is seen waiting for it, trying or
asleep, and that one then takes it: one take of a lock that is not
free, whatever the machine is doing.  => T when both are back."
  (let ((held (bt:make-semaphore))
        (sleeps (graph-db::tried-lock-sleeps lock)))
    (%tl-threads
     2 (lambda (i)
         (if (zerop i)
             (graph-db::with-tried-lock (lock)
               (bt:signal-semaphore held)
               (loop repeat 1000
                     until (or (plusp (car (graph-db::tried-lock-trying
                                            lock)))
                               (< sleeps (graph-db::tried-lock-sleeps
                                          lock)))
                     do (sleep 0.01)))
             (when (bt:wait-on-semaphore held :timeout 10)
               (graph-db::with-tried-lock (lock) t)))))))

#+sbcl
(test a-free-lock-is-got-by-trying
  "With tries enough to outlast the holder, whenever it looks."
  (%tl-with ((graph-db::*processors-online* 8)
             (graph-db::*lock-tries* most-positive-fixnum))
    (let* ((lock (graph-db::make-tried-lock "test"))
           (tries (graph-db::tried-lock-tries lock)))
      (is-true (%tl-contend lock))
      (is (= (1+ tries) (graph-db::tried-lock-tries lock))))))

#+sbcl
(test nobody-tries-when-the-waiters-fill-the-processors
  (%tl-with ((graph-db::*processors-online* 1))
    (let* ((lock (graph-db::make-tried-lock "test"))
           (tries (graph-db::tried-lock-tries lock))
           (sleeps (graph-db::tried-lock-sleeps lock)))
      (is-true (%tl-contend lock))
      (is (= tries (graph-db::tried-lock-tries lock)))
      (is (= (1+ sleeps) (graph-db::tried-lock-sleeps lock))))))

#+sbcl
(test no-tries-means-the-plain-lock
  (%tl-with ((graph-db::*processors-online* 8)
             (graph-db::*lock-tries* 0))
    (let* ((lock (graph-db::make-tried-lock "test"))
           (tries (graph-db::tried-lock-tries lock))
           (sleeps (graph-db::tried-lock-sleeps lock)))
      (is-true (%tl-contend lock))
      (is (= tries (graph-db::tried-lock-tries lock)))
      (is (= (1+ sleeps) (graph-db::tried-lock-sleeps lock))))))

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
        (is (<= (%tl-most-trying lock 6) 1))
        (is (< tries (graph-db::tried-lock-tries lock)))))
    (%tl-with ((graph-db::*lock-triers* 3))
      (is (<= (%tl-most-trying (graph-db::make-tried-lock "test") 6) 3)))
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
(test a-thread-that-only-sleeps-still-gets-a-tried-lock
  "Two threads that try keep taking the lock, with a little between; a
third that may only sleep on it takes it three times all the same.  A
guard against a sleeper that never wakes to a free lock, not a measure
of fairness: SBCL's own lock is no fairer (GH #10056's review)."
  (%tl-with ((graph-db::*processors-online* 8))
    (let ((lock (graph-db::make-tried-lock "test"))
          (stop nil)
          (takes 0))
      (is-true
       (%tl-threads
        3 (lambda (i)
            (if (< i 2)
                (loop until stop
                      do (graph-db::with-tried-lock (lock)
                           (dotimes (spin 2000) (sb-ext:spin-loop-hint)))
                         (dotimes (spin 6000) (sb-ext:spin-loop-hint)))
                (unwind-protect
                     (let ((graph-db:*lock-tries* 0))
                       (sleep 0.05)
                       (dotimes (k 3)
                         (graph-db::with-tried-lock (lock)
                           (incf takes))
                         (sleep 0.01)))
                  (setf stop t))))
        :timeout 60))
      (is (= 3 takes)))))

#+sbcl
(test the-default-is-two-threads-trying
  (is (eql 2 graph-db::*lock-triers*)))

#+sbcl
(test a-time-limit-never-leaves-a-tried-lock-held
  "The limit runs out while the thread tries.  The concurrency suite's
A-TIME-LIMIT-LEAVES-THE-MANAGER-LOCK-FREE has it asleep and holding too."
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
