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
(test with-no-tries-a-thread-only-sleeps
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
  (dolist (name '("*LOCK-TRIES*" "*LOCK-TRIERS*" "*LOCK-PATIENCE*"))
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

;; Four times, the first design's, made the longest wait 2.3 times the
;; plain lock's with 16 writers on 32 cores (GH #10063).
(test a-sleeper-s-default-patience-is-twice-the-waiting-threads
  (is (eql 2 graph-db::*lock-patience*))
  (is (eql 8 graph-db::*lock-patience-floor*)))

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

;;; --- A sleeper is handed the lock (GH #10063) ------------------------------
;;;
;;; docs/superpowers/specs/2026-12-24-fair-tried-lock-design.md, and its
;;; model, docs/tla/TriedLock.tla.

#+sbcl
(defvar *tl-wait* nil "The take's place in the queue, in a thread that
binds this to a cons: what %JOIN-LOCK-QUEUE gave it.")

#+sbcl
(defmacro %tl-noting-waits (&body body)
  "BODY with every thread's joining of a queue noted in its *TL-WAIT*."
  (let ((join (gensym "JOIN")))
    `(let ((,join (fdefinition 'graph-db::%join-lock-queue)))
       (unwind-protect
            (progn
              (setf (fdefinition 'graph-db::%join-lock-queue)
                    (lambda (lock)
                      (let ((wait (funcall ,join lock)))
                        (when *tl-wait* (setf (car *tl-wait*) wait))
                        wait)))
              ,@body)
         (setf (fdefinition 'graph-db::%join-lock-queue) ,join)))))

#+sbcl
(defun %tl-spin (count)
  (dotimes (spin count) (sb-ext:spin-loop-hint)))

#+sbcl
(defun %tl-sleeping (lock count)
  "Wait until COUNT takes are asleep on LOCK.  => whether they are."
  (loop repeat 1000
        until (= count (car (graph-db::tried-lock-sleeping lock)))
        do (sleep 0.005))
  (= count (car (graph-db::tried-lock-sleeping lock))))

#+sbcl
(test turns-count-the-takes-of-threads-that-did-not-hold-it
  (let ((lock (graph-db::make-tried-lock "test")))
    (graph-db::with-tried-lock (lock)
      (is (= 1 (graph-db::tried-lock-turns lock)))
      (graph-db::with-tried-lock (lock)
        (is (= 1 (graph-db::tried-lock-turns lock)) "a second take adds none")))
    (graph-db::with-tried-lock (lock)
      (is (= 2 (graph-db::tried-lock-turns lock))))))

#+sbcl
(test a-sleeper-is-handed-the-lock-within-its-patience
  "Two threads that try keep taking the lock; a third may only sleep.  Each
time it is passed no more than its patience and two turns, and nobody ever
runs under a lock that is kept for a sleeper."
  ;; No limit on a reservation: this counts turns, not time.
  (%tl-with ((graph-db::*processors-online* 8) (graph-db::*lock-keep* nil))
    (%tl-noting-waits
      (let ((lock (graph-db::make-tried-lock "test"))
            (stop nil)
            (passed '())
            (under-a-reservation 0))
        (flet ((take (function)
                 (graph-db::with-tried-lock (lock)
                   (when (graph-db::tried-lock-reserved lock)
                     (incf under-a-reservation))
                   (funcall function))))
          (is-true
           (%tl-threads
            3 (lambda (i)
                (if (< i 2)
                    (loop until stop
                          do (take (lambda () (%tl-spin 2000)))
                             (%tl-spin 500))
                    (unwind-protect
                         (let ((graph-db:*lock-tries* 0)
                               (*tl-wait* (list nil)))
                           (sleep 0.05)
                           (dotimes (k 5)
                             (setf (car *tl-wait*) nil)
                             (take
                              (lambda ()
                                (let ((wait (car *tl-wait*)))
                                  (when wait
                                    (push (list
                                           (- (graph-db::tried-lock-turns lock)
                                              (graph-db::lock-wait-joined wait)
                                              1)
                                           (graph-db::lock-wait-patience wait))
                                          passed)))))
                             (sleep 0.01)))
                      (setf stop t))))
            :timeout 60)))
        (is (plusp (length passed)) "it slept at least once")
        (is (every (lambda (p) (<= (first p) (+ 2 (second p)))) passed)
            "passed and patience: ~S" passed)
        (is (zerop under-a-reservation))
        (is (null (graph-db::tried-lock-reserved lock)))
        (is (null (graph-db::tried-lock-queue lock)))
        (is (zerop (car (graph-db::tried-lock-sleeping lock))))))))

#+sbcl
(test a-starved-sleeper-is-handed-the-lock
  "With no patience at all, the first pass reserves the lock."
  (%tl-with ((graph-db::*processors-online* 8)
             (graph-db::*lock-patience* 0)
             (graph-db::*lock-patience-floor* 0))
    (let ((lock (graph-db::make-tried-lock "test"))
          (stop nil)
          (takes 0))
      (is-true
       (%tl-threads
        3 (lambda (i)
            (if (< i 2)
                (loop until stop
                      do (graph-db::with-tried-lock (lock) (%tl-spin 2000))
                         (%tl-spin 500))
                (unwind-protect
                     (let ((graph-db:*lock-tries* 0))
                       (sleep 0.05)
                       (dotimes (k 20)
                         (graph-db::with-tried-lock (lock) (incf takes))
                         (sleep 0.002)))
                  (setf stop t))))
        :timeout 60))
      (is (= 20 takes))
      (is (plusp (graph-db::tried-lock-handed lock))))))

#+sbcl
(defun %tl-join (thread)
  "Wait 20 s for THREAD.  => whether it ended."
  (not (eq :still-running
           (sb-thread:join-thread thread :timeout 20
                                         :default :still-running))))

#+sbcl
(test a-release-wakes-the-oldest-sleeper
  "By the release, not by the sleeper's own look, which is out of reach;
and a sleeper that has not been passed its patience is handed nothing."
  (%tl-with ((graph-db::*lock-look* 30)
             (graph-db::*lock-patience-floor* most-positive-fixnum))
    (let ((lock (graph-db::make-tried-lock "test"))
          (got nil)
          (thread nil))
      (graph-db::with-tried-lock (lock)
        (setf thread (bt:make-thread
                      (lambda ()
                        (let ((graph-db:*lock-tries* 0))
                          (graph-db::with-tried-lock (lock)
                            (setf got t))))))
        (is-true (%tl-sleeping lock 1)))
      (is-true (%tl-join thread))
      (is-true got)
      (is (zerop (graph-db::tried-lock-handed lock))))))

#+sbcl
(test a-lock-reserved-meanwhile-is-let-go
  "A thread looks, sees no reservation, and takes the mutex; the lock was
reserved for another in between.  It lets go and runs nothing until the
reservation is gone."
  (let* ((lock (graph-db::make-tried-lock "test"))
         (look (fdefinition 'graph-db::%reserved-for-another-p))
         (other (bt:make-thread (lambda () (sleep 30))))
         (wait (graph-db::make-lock-wait other 0 0))
         (looks 0)
         (ran-reserved :not-run)
         (thread nil)
         (taker nil)
         (keep graph-db::*lock-keep*))
    (setf (graph-db::tried-lock-reserved lock) wait)
    (unwind-protect
         (progn
           ;; The thread it is kept for never comes: no limit here.
           (setf graph-db::*lock-keep* nil)
           (setf (fdefinition 'graph-db::%reserved-for-another-p)
                 (lambda (lock)
                   ;; The taker's first look is the one before the take.
                   (if (eq taker sb-thread:*current-thread*)
                       (and (< 1 (incf looks)) (funcall look lock))
                       (funcall look lock))))
           (setf thread
                 (bt:make-thread
                  (lambda ()
                    (setf taker sb-thread:*current-thread*)
                    (let ((graph-db:*lock-tries* 0))
                      (graph-db::with-tried-lock (lock)
                        (setf ran-reserved
                              (graph-db::tried-lock-reserved lock)))))))
           (is-true (%tl-sleeping lock 1) "it let go, and sleeps")
           (is (eq :not-run ran-reserved))
           (is (null (sb-thread:mutex-owner
                      (graph-db::tried-lock-mutex lock))))
           (setf (graph-db::tried-lock-reserved lock) nil)
           (is-true (%tl-join thread) "its own look finds the lock")
           (is (null ran-reserved)))
      (setf (fdefinition 'graph-db::%reserved-for-another-p) look
            graph-db::*lock-keep* keep)
      (sb-thread:terminate-thread other))))

#+sbcl
(test a-sleeper-joins-before-its-last-try
  "The holder lets go between a thread's failed take and its joining the
queue, and so wakes nobody.  The thread finds the lock free by trying once
more after it has joined: not by its own look, which is put out of reach."
  (%tl-with ((graph-db::*lock-look* 30))
    (let* ((lock (graph-db::make-tried-lock "test"))
           (join (fdefinition 'graph-db::%join-lock-queue))
           (about-to-join (bt:make-semaphore))
           (released (bt:make-semaphore))
           (got nil))
      (unwind-protect
           (progn
             (setf (fdefinition 'graph-db::%join-lock-queue)
                   (lambda (lock)
                     (bt:signal-semaphore about-to-join)
                     (bt:wait-on-semaphore released :timeout 10)
                     (funcall join lock)))
             (is-true
              (%tl-threads
               2 (lambda (i)
                   (if (zerop i)
                       (progn
                         (graph-db::with-tried-lock (lock)
                           (bt:wait-on-semaphore about-to-join :timeout 10))
                         (bt:signal-semaphore released))
                       (let ((graph-db:*lock-tries* 0))
                         (sleep 0.05)
                         (graph-db::with-tried-lock (lock) (setf got t)))))
               :timeout 5)
              "the sleeper was back within 5 s"))
        (bt:signal-semaphore released)
        (setf (fdefinition 'graph-db::%join-lock-queue) join))
      (is-true got))))

;;; --- Leaving, and takes outside the rule -----------------------------------

#+sbcl
(defun %tl-plainly-held (lock function)
  "Call FUNCTION while another thread holds LOCK's mutex in the plain way;
FUNCTION is given a function that makes it let go."
  (let ((held (bt:make-semaphore))
        (let-go (bt:make-semaphore)))
    (bt:make-thread
     (lambda ()
       (sb-thread:with-recursive-lock ((graph-db::tried-lock-mutex lock))
         (bt:signal-semaphore held)
         (bt:wait-on-semaphore let-go :timeout 60))))
    (bt:wait-on-semaphore held :timeout 10)
    (unwind-protect
         (funcall function (lambda () (bt:signal-semaphore let-go)))
      (bt:signal-semaphore let-go))))

#+sbcl
(test a-plain-take-leaves-nobody-asleep-for-long
  "Its release wakes nobody; the sleeper's own look finds the lock."
  (let ((lock (graph-db::make-tried-lock "test"))
        (got nil))
    (%tl-plainly-held
     lock
     (lambda (let-go)
       (let ((thread (bt:make-thread
                      (lambda ()
                        (let ((graph-db:*lock-tries* 0))
                          (graph-db::with-tried-lock (lock)
                            (setf got t)))))))
         (is-true (%tl-sleeping lock 1))
         (funcall let-go)
         (loop repeat 200 until got do (sleep 0.005))
         (is-true got "within a second")
         (is-true (%tl-join thread)))))))

#+sbcl
(test a-leaver-passes-on-what-it-was-given
  "Of two takes asleep, the older is woken and then leaves: the younger is
woken in its place.  With the lock reserved for it, the reservation goes."
  (dolist (given '(:wake :reservation))
    (let* ((lock (graph-db::make-tried-lock "test"))
           (older (graph-db::%join-lock-queue lock))
           (younger (graph-db::%join-lock-queue lock)))
      (ecase given
        (:wake (setf (graph-db::lock-wait-woken older) t))
        (:reservation (setf (graph-db::tried-lock-reserved lock) older)))
      (graph-db::%leave-lock-queue lock older)
      (is (equal (list younger) (graph-db::tried-lock-queue lock)))
      (is (= 1 (car (graph-db::tried-lock-sleeping lock))))
      (is (null (graph-db::tried-lock-reserved lock)) "~A" given)
      (is-true (graph-db::lock-wait-woken younger) "~A" given)
      (is (= 1 (sb-thread:semaphore-count
                (graph-db::lock-wait-semaphore younger)))))
    (let* ((lock (graph-db::make-tried-lock "test"))
           (older (graph-db::%join-lock-queue lock))
           (younger (graph-db::%join-lock-queue lock)))
      (graph-db::%leave-lock-queue lock older)
      ;; It may have been woken and not have looked yet (the review of
      ;; GH #10063); a wake costs the younger one look.
      (is-true (graph-db::lock-wait-woken younger)
               "a leaver that was given nothing wakes the next too"))))

#+sbcl
(test a-sleeper-under-a-time-limit-leaves-the-lock-to-the-next
  "The lock is kept for a sleeper whose time limit runs out; the next
sleeper has it, though nobody lets go after that and its own look is out
of reach."
  (%tl-with ((graph-db::*lock-look* 30) (graph-db::*lock-keep* 30))
    (%tl-noting-waits
      (let ((lock (graph-db::make-tried-lock "test"))
            (first-wait (list nil))
            (timed-out nil)
            (got nil))
        (%tl-plainly-held
         lock
         (lambda (let-go)
           (let ((one (bt:make-thread
                       (lambda ()
                         (let ((graph-db:*lock-tries* 0)
                               (*tl-wait* first-wait))
                           (handler-case
                               (sb-ext:with-timeout 1
                                 (graph-db::with-tried-lock (lock) nil))
                             (sb-ext:timeout () (setf timed-out t)))))))
                 (two nil))
             (is-true (%tl-sleeping lock 1))
             (setf two (bt:make-thread
                        (lambda ()
                          (let ((graph-db:*lock-tries* 0))
                            (graph-db::with-tried-lock (lock)
                              (setf got t))))))
             (is-true (%tl-sleeping lock 2))
             ;; As a release would have it, and then the plain holder goes.
             (%tl-reserve lock (car first-wait))
             (funcall let-go)
             (is-true (%tl-join one))
             (loop repeat 1000 until got do (sleep 0.005))
             (is-true (%tl-join two)))))
        (is-true timed-out)
        (is-true got)
        (is (null (graph-db::tried-lock-reserved lock)))
        (is (null (graph-db::tried-lock-queue lock)))
        (is (zerop (car (graph-db::tried-lock-sleeping lock))))))))

#+sbcl
(test a-handler-of-a-sleeping-thread-may-take-the-lock
  "A take made by an interrupt of a thread that sleeps on the lock, with
the lock kept for that thread: it gets the lock, and the outer take still
has its reservation."
  (%tl-with ((graph-db::*lock-look* 30) (graph-db::*lock-keep* 30))
    (%tl-noting-waits
      (let ((lock (graph-db::make-tried-lock "test"))
            (wait (list nil))
            (inner nil) (kept nil) (outer nil))
        (%tl-plainly-held
         lock
         (lambda (let-go)
           (let ((thread (bt:make-thread
                          (lambda ()
                            (let ((graph-db:*lock-tries* 0)
                                  (*tl-wait* wait))
                              (graph-db::with-tried-lock (lock)
                                (setf outer t)))))))
             (is-true (%tl-sleeping lock 1))
             (%tl-reserve lock (car wait))
             (funcall let-go)
             (sleep 0.1)
             (sb-thread:interrupt-thread
              thread
              (lambda ()
                (graph-db::with-tried-lock (lock)
                  (setf inner t
                        kept (eq (car wait)
                                 (graph-db::tried-lock-reserved lock))))))
             (is-true (%tl-join thread)))))
        (is-true inner)
        (is-true kept "the reservation is the outer take's meanwhile")
        (is-true outer)
        (is (null (graph-db::tried-lock-reserved lock)))))))

;;; From the whole-branch review of GH #10063.

#+sbcl
(defun %tl-clean-p (lock)
  "Is nothing left on LOCK: no owner, sleeper, reservation or trier?"
  (and (null (sb-thread:mutex-owner (graph-db::tried-lock-mutex lock)))
       (null (graph-db::tried-lock-queue lock))
       (null (graph-db::tried-lock-reserved lock))
       (zerop (car (graph-db::tried-lock-sleeping lock)))
       (zerop (car (graph-db::tried-lock-trying lock)))))

#+sbcl
(defun %tl-in-mutex-p (thread lock)
  "Wait two seconds for THREAD to block in LOCK's mutex.  => whether."
  (loop repeat 400
        thereis (let ((for (sb-thread::thread-waiting-for thread)))
                  ;; With a time limit SBCL has (LIMIT . MUTEX) here.
                  (eq (if (consp for) (cdr for) for)
                      (graph-db::tried-lock-mutex lock)))
        do (sleep 0.005)))

#+sbcl
(test a-fault-while-letting-go-leaves-the-mutex-free
  "The holder cannot do the queue's bookkeeping, here because it holds the
queue's own lock, and SBCL signals: the mutex is freed all the same."
  (let* ((lock (graph-db::make-tried-lock "test"))
         (meta (graph-db::tried-lock-meta lock))
         (got nil) (failed nil) (sleeper nil))
    (is-true
     (%tl-threads
      1 (lambda (i)
          (declare (ignore i))
          (handler-case
              (graph-db::with-tried-lock (lock)
                (setf sleeper
                      (bt:make-thread
                       (lambda ()
                         (let ((graph-db:*lock-tries* 0))
                           (graph-db::with-tried-lock (lock)
                             (setf got t))))))
                (%tl-sleeping lock 1)
                (sb-thread:grab-mutex meta))
            (error () (setf failed t)))
          (when (sb-thread:holding-mutex-p meta)
            (sb-thread:release-mutex meta)))))
    (is-true failed)
    (is-true (%tl-join sleeper) "the sleeper's own look finds the lock")
    (is-true got)
    (is-true (%tl-clean-p lock))))

#+sbcl
(test a-handler-take-while-a-sleeper-looks-leaks-nothing
  "A sleeper that looks again and again, and takes of the lock made by
interrupts of it: no interrupt lands while it holds the queue's lock."
  (%tl-with ((graph-db::*processors-online* 8)
             (graph-db::*lock-look* 0.000001))
    (let* ((lock (graph-db::make-tried-lock "test"))
           (stop nil) (errors '()) (done 0) (sent 0)
           (sleeper (bt:make-thread
                     (lambda ()
                       (let ((graph-db:*lock-tries* 0))
                         (loop until stop
                               do (handler-case
                                      (graph-db::with-tried-lock (lock) nil)
                                    (error (e) (push e errors))))))))
           (holders (loop repeat 3
                          collect
                          (bt:make-thread
                           (lambda ()
                             (loop until stop
                                   do (handler-case
                                          (graph-db::with-tried-lock (lock)
                                            (%tl-spin 3000))
                                        (error (e) (push e errors))))))))
           (end (+ (get-internal-real-time)
                   (* 20 internal-time-units-per-second))))
      (loop while (and (< sent 20000) (null errors)
                       (< (get-internal-real-time) end))
            do (sb-thread:interrupt-thread
                sleeper
                (lambda ()
                  (unwind-protect
                       (handler-case
                           (let ((graph-db:*lock-tries* 0))
                             (graph-db::with-tried-lock (lock) nil))
                         (error (e) (push e errors)))
                    (incf done))))
               (incf sent)
               (loop until (or (>= done sent) errors
                               (> (get-internal-real-time) end))
                     do (sb-ext:spin-loop-hint))
               (%tl-spin (random 3000)))
      (setf stop t)
      (is (null errors) "~A" (first errors))
      (is-true (%tl-join sleeper))
      (is-true (every #'%tl-join holders))
      (is-true (%tl-clean-p lock)))))

#+sbcl
(test a-woken-sleeper-unwound-before-it-looks-passes-its-wake-on
  "The older of two sleepers is woken and unwound just before its look.
The younger has the lock, though its own look is out of reach."
  (%tl-with ((graph-db::*lock-look* 30))
    (let* ((lock (graph-db::make-tried-lock "test"))
           (look (fdefinition 'graph-db::%reserved-for-another-p))
           (go-on (bt:make-semaphore))
           (armed nil) (at-look nil) (got nil)
           (holder nil) (older nil) (younger nil))
      (unwind-protect
           (progn
             (setf (fdefinition 'graph-db::%reserved-for-another-p)
                   (lambda (lock)
                     (when (and armed (eq older sb-thread:*current-thread*))
                       (setf at-look t)
                       (loop (sb-ext:spin-loop-hint)))
                     (funcall look lock)))
             (setf holder (bt:make-thread
                           (lambda ()
                             (graph-db::with-tried-lock (lock)
                               (bt:wait-on-semaphore go-on :timeout 60)))))
             (loop repeat 400
                   until (sb-thread:mutex-owner
                          (graph-db::tried-lock-mutex lock))
                   do (sleep 0.005))
             (setf older (bt:make-thread
                          (lambda ()
                            (let ((graph-db:*lock-tries* 0))
                              (catch 'out
                                (graph-db::with-tried-lock (lock) nil))))))
             (is-true (%tl-sleeping lock 1))
             (setf younger (bt:make-thread
                            (lambda ()
                              (let ((graph-db:*lock-tries* 0))
                                (graph-db::with-tried-lock (lock)
                                  (setf got t))))))
             (is-true (%tl-sleeping lock 2))
             (setf armed t)
             (bt:signal-semaphore go-on)
             (is-true (%tl-join holder))
             (loop repeat 2000 until at-look do (sleep 0.005))
             (is-true at-look "the older is woken and about to look")
             (sb-thread:interrupt-thread older
                                         (lambda () (throw 'out nil)))
             (is-true (%tl-join older))
             (loop repeat 1000 until got do (sleep 0.005))
             (is-true got "the younger was woken by the leaver")
             (is-true (%tl-join younger))
             (is-true (%tl-clean-p lock)))
        (setf (fdefinition 'graph-db::%reserved-for-another-p) look)))))

#+sbcl
(test a-time-limit-that-runs-out-in-the-mutex-leaves-the-lock
  "The lock is kept for a sleeper, which waits in the mutex that another
holds in the plain way; its time limit runs out there."
  (%tl-with ((graph-db::*lock-keep* 30))
    (let ((lock (graph-db::make-tried-lock "test"))
          (timed-out nil) (got nil))
      (%tl-plainly-held
       lock
       (lambda (let-go)
         (let ((one (bt:make-thread
                     (lambda ()
                       (let ((graph-db:*lock-tries* 0))
                         (handler-case
                             (sb-ext:with-timeout 1.5
                               (graph-db::with-tried-lock (lock) nil))
                           (sb-ext:timeout () (setf timed-out t)))))))
               (two nil))
           (is-true (%tl-sleeping lock 1))
           (setf two (bt:make-thread
                      (lambda ()
                        (let ((graph-db:*lock-tries* 0))
                          (graph-db::with-tried-lock (lock)
                            (setf got t))))))
           (is-true (%tl-sleeping lock 2))
           ;; As a release would have it; ONE's next look finds it.
           (%tl-reserve lock (first (graph-db::tried-lock-queue lock)))
           (is-true (%tl-in-mutex-p one lock) "it waits in the mutex")
           (is-true (%tl-join one))
           (is-true timed-out)
           (is (null (graph-db::tried-lock-reserved lock)))
           (is (= 1 (length (graph-db::tried-lock-queue lock))))
           (is (= 1 (car (graph-db::tried-lock-sleeping lock))))
           (is-false got)
           (funcall let-go)
           (is-true (%tl-join two)))))
      (is-true got)
      (is-true (%tl-clean-p lock)))))

#+sbcl
(test a-handler-take-sleeps-behind-its-own-outer-take
  "A thread waits in the mutex for a lock kept for it, and an interrupt of
it takes the lock: that take sleeps too, runs first, and leaves the outer
take its reservation."
  (%tl-with ((graph-db::*lock-keep* 30))
    (%tl-noting-waits
      (let ((lock (graph-db::make-tried-lock "test"))
            (wait (list nil))
            (inner nil) (kept nil) (outer nil) (failed nil))
        (%tl-plainly-held
         lock
         (lambda (let-go)
           (let ((thread (bt:make-thread
                          (lambda ()
                            (let ((graph-db:*lock-tries* 0)
                                  (*tl-wait* wait))
                              (graph-db::with-tried-lock (lock)
                                (setf outer t)))))))
             (is-true (%tl-sleeping lock 1))
             (%tl-reserve lock (car wait))
             (is-true (%tl-in-mutex-p thread lock))
             (sb-thread:interrupt-thread
              thread
              (lambda ()
                (handler-case
                    (let ((graph-db:*lock-tries* 0)
                          (*tl-wait* nil))
                      (graph-db::with-tried-lock (lock)
                        (setf inner t
                              kept (eq (car wait)
                                       (graph-db::tried-lock-reserved lock)))))
                  (error () (setf failed t)))))
             (is-true (%tl-sleeping lock 2) "the handler's take sleeps too")
             (is-false inner)
             (funcall let-go)
             (is-true (%tl-join thread)))))
        (is-false failed)
        (is-true inner)
        (is-true kept "the reservation is the outer take's meanwhile")
        (is-true outer)
        (is-true (%tl-clean-p lock))))))

#+sbcl
(test a-patience-of-nil-is-none
  "As with the other two settings, NIL is 0."
  (%tl-with ((graph-db::*lock-patience* nil)
             (graph-db::*lock-patience-floor* nil))
    (let ((lock (graph-db::make-tried-lock "test"))
          (got nil) (thread nil))
      (graph-db::with-tried-lock (lock)
        (setf thread (bt:make-thread
                      (lambda ()
                        (let ((graph-db:*lock-tries* 0))
                          (handler-case
                              (graph-db::with-tried-lock (lock)
                                (setf got t))
                            (error () nil))))))
        (loop repeat 200
              until (plusp (graph-db::tried-lock-sleeps lock))
              do (sleep 0.005))
        (sleep 0.05))
      (is-true (%tl-join thread))
      (is-true got))))

;;; A reservation that lapses (GH #10063, the spec's section 13).

#+sbcl
(defun %tl-reserve (lock wait &key (ago 0))
  "Keep LOCK for WAIT, as a release AGO seconds back would have."
  (sb-thread:with-mutex ((graph-db::tried-lock-meta lock))
    (setf (graph-db::tried-lock-reserved-at lock)
          (- (get-internal-real-time)
             (round (* ago internal-time-units-per-second)))
          (graph-db::tried-lock-reserved lock) wait)))

#+sbcl
(defmacro %tl-with-fake-sleeper ((wait lock &key lapsed) &body body)
  "BODY with WAIT the take of a thread that never looks, oldest in LOCK's
queue."
  (let ((thread (gensym "THREAD")))
    `(let* ((,thread (bt:make-thread (lambda () (sleep 60))))
            (,wait (graph-db::make-lock-wait ,thread 0 0)))
       (unwind-protect
            (progn
              (sb-thread:with-mutex ((graph-db::tried-lock-meta ,lock))
                (setf (graph-db::lock-wait-lapsed ,wait) ,lapsed)
                (push ,wait (graph-db::tried-lock-queue ,lock))
                (incf (car (graph-db::tried-lock-sleeping ,lock))))
              ,@body)
         (sb-thread:with-mutex ((graph-db::tried-lock-meta ,lock))
           (graph-db::%unqueue ,lock ,wait))
         (sb-thread:terminate-thread ,thread)))))

#+sbcl
(test a-reservation-not-taken-up-lapses
  "The lock is kept for a take whose thread does not come.  Another thread
has the lock once the limit is over; the take stays queued, lapsed, and
was woken to look."
  (%tl-with ((graph-db::*lock-keep* 0.05))
    (let ((lock (graph-db::make-tried-lock "test"))
          (got nil))
      (%tl-with-fake-sleeper (wait lock)
        (%tl-reserve lock wait)
        (is-true (%tl-threads 1 (lambda (i)
                                  (declare (ignore i))
                                  (graph-db::with-tried-lock (lock)
                                    (setf got t)))
                              :timeout 5))
        (is-true got)
        (is-true (graph-db::lock-wait-lapsed wait))
        (is (null (graph-db::tried-lock-reserved lock)))
        (is (member wait (graph-db::tried-lock-queue lock)))
        (is (= 1 (graph-db::tried-lock-lapsed lock)))
        (is (= 1 (sb-thread:semaphore-count
                  (graph-db::lock-wait-semaphore wait))))))))

#+sbcl
(test a-lock-is-kept-until-its-limit-and-without-one-for-good
  (dolist (keep '(30 nil))
    (%tl-with ((graph-db::*lock-keep* keep))
      (let ((lock (graph-db::make-tried-lock "test")))
        (%tl-with-fake-sleeper (wait lock)
          ;; Long ago, where there is no limit.
          (%tl-reserve lock wait :ago (if keep 1 1000))
          (is-true (graph-db::%reserved-for-another-p lock) "~A" keep)
          (is-false (graph-db::lock-wait-lapsed wait))
          (is (eq wait (graph-db::tried-lock-reserved lock)))
          (is (zerop (graph-db::tried-lock-lapsed lock))))))))

#+sbcl
(test a-release-does-not-look-at-a-lapsed-take
  "The oldest take is lapsed.  A release wakes the next one, whose own
look is out of reach, and it is for that one that the lock is kept."
  (%tl-with ((graph-db::*lock-look* 30)
             (graph-db::*lock-keep* 30)
             (graph-db::*lock-patience* 0)
             (graph-db::*lock-patience-floor* 0))
    (%tl-noting-waits
      (let ((lock (graph-db::make-tried-lock "test"))
            (wait (list nil))
            (got nil) (sleeper nil))
        (%tl-with-fake-sleeper (lapsed lock :lapsed t)
          (graph-db::with-tried-lock (lock)
            (setf sleeper
                  (bt:make-thread
                   (lambda ()
                     (let ((graph-db:*lock-tries* 0)
                           (*tl-wait* wait))
                       (graph-db::with-tried-lock (lock)
                         (setf got t))))))
            (is-true (%tl-sleeping lock 2))
            ;; A turn more, so that the sleeper is owed the lock.
            (incf (car (graph-db::tried-lock-turn-cell lock))))
          (is-true (%tl-join sleeper))
          (is-true got)
          (is (= 1 (graph-db::tried-lock-handed lock)))
          (is-true (graph-db::lock-wait-lapsed lapsed))
          (is (null (graph-db::tried-lock-reserved lock))))))))

#+sbcl
(test a-lapsed-take-is-a-sleeper-again-once-it-looks
  "A sleeper's reservation lapses while another holds the mutex.  It
leaves the mutex within the limit, looks, and is no longer lapsed."
  (%tl-with ((graph-db::*lock-keep* 0.05))
    (%tl-noting-waits
      (let ((lock (graph-db::make-tried-lock "test"))
            (wait (list nil))
            (got nil))
        (%tl-plainly-held
         lock
         (lambda (let-go)
           (let ((thread (bt:make-thread
                          (lambda ()
                            (let ((graph-db:*lock-tries* 0)
                                  (*tl-wait* wait))
                              (graph-db::with-tried-lock (lock)
                                (setf got t)))))))
             (is-true (%tl-sleeping lock 1))
             (%tl-reserve lock (car wait))
             (is-true (%tl-in-mutex-p thread lock))
             ;; Another thread looks, after the limit.
             (sleep 0.06)
             (is-false (graph-db::%reserved-for-another-p lock))
             (is (= 1 (graph-db::tried-lock-lapsed lock)))
             (is (null (graph-db::tried-lock-reserved lock)))
             (loop repeat 400
                   while (graph-db::lock-wait-lapsed (car wait))
                   do (sleep 0.005))
             (is-false (graph-db::lock-wait-lapsed (car wait))
                       "it looked, and is a sleeper again")
             (is-false got)
             (is (= 1 (car (graph-db::tried-lock-sleeping lock))))
             (funcall let-go)
             (is-true (%tl-join thread)))))
        (is-true got)
        (is-true (%tl-clean-p lock))))))

#+sbcl
(test a-sleeper-that-gets-the-mutex-late-lets-go-of-a-lock-kept-for-another
  "It waits in the mutex; meanwhile the lock is kept for another take.  It
gets the mutex, runs nothing, and lets go."
  (%tl-with ((graph-db::*lock-keep* 30))
    (%tl-noting-waits
      (let ((lock (graph-db::make-tried-lock "test"))
            (wait (list nil))
            (ran nil))
        (%tl-plainly-held
         lock
         (lambda (let-go)
           (let ((thread (bt:make-thread
                          (lambda ()
                            (let ((graph-db:*lock-tries* 0)
                                  (*tl-wait* wait))
                              (graph-db::with-tried-lock (lock)
                                (setf ran t)))))))
             (is-true (%tl-sleeping lock 1))
             (%tl-reserve lock (car wait))
             (is-true (%tl-in-mutex-p thread lock))
             (%tl-with-fake-sleeper (other lock)
               (%tl-reserve lock other)
               (funcall let-go)
               (sleep 0.3)
               (is-false ran "nothing runs under a lock kept for another")
               (is (null (sb-thread:mutex-owner
                          (graph-db::tried-lock-mutex lock))))
               (%tl-reserve lock nil))
             (is-true (%tl-join thread)))))
        (is-true ran)
        (is-true (%tl-clean-p lock))))))

#+sbcl
(test a-sleeper-stopped-in-a-handler-holds-nobody-up
  "A sleeper is stopped by an interrupt that does not touch the lock.  The
lock is kept for it, the reservation lapses, and the others go on; when it
goes on itself it has the lock."
  (%tl-with ((graph-db::*processors-online* 8)
             (graph-db::*lock-keep* 0.02)
             (graph-db::*lock-patience* 0)
             (graph-db::*lock-patience-floor* 2))
    (let* ((lock (graph-db::make-tried-lock "test"))
           (stop nil) (takes (list 0)) (got nil)
           (go-on (bt:make-semaphore))
           (stopped (bt:make-semaphore))
           (sleeper nil) (workers '()))
      (unwind-protect
           (progn
             (graph-db::with-tried-lock (lock)
               (setf sleeper
                     (bt:make-thread
                      (lambda ()
                        (let ((graph-db:*lock-tries* 0))
                          (graph-db::with-tried-lock (lock)
                            (setf got t))))))
               (is-true (%tl-sleeping lock 1))
               (sb-thread:interrupt-thread
                sleeper
                (lambda ()
                  (bt:signal-semaphore stopped)
                  (bt:wait-on-semaphore go-on :timeout 60)))
               (is-true (bt:wait-on-semaphore stopped :timeout 10)))
             (setf workers
                   (loop repeat 2
                         collect
                         (bt:make-thread
                          (lambda ()
                            (loop until stop
                                  do (graph-db::with-tried-lock (lock)
                                       (sb-ext:atomic-incf (car takes))
                                       (%tl-spin 2000))
                                     (%tl-spin 500))))))
             (sleep 0.3)
             (let ((before (car takes)))
               (sleep 0.5)
               (is (< 100 (- (car takes) before))
                   "the others took the lock ~D times in half a second"
                   (- (car takes) before)))
             (is (plusp (graph-db::tried-lock-lapsed lock)))
             (is-false got))
        (bt:signal-semaphore go-on)
        (loop repeat 1000 until got do (sleep 0.005))
        (setf stop t))
      (is-true got "the sleeper has the lock once it goes on")
      (is-true (%tl-join sleeper))
      (is-true (every #'%tl-join workers))
      (is-true (%tl-clean-p lock)))))

#+sbcl
(test a-lock-whose-reservations-lapse-all-the-time-still-excludes
  "Every reservation is over its limit almost at once, beside takes that
only sleep and time limits that run out: one holder at a time, every take
that ran is counted, and nothing is left on the lock."
  (%tl-with ((graph-db::*processors-online* 8)
             (graph-db::*lock-keep* 0.00002)
             (graph-db::*lock-patience* 0)
             (graph-db::*lock-patience-floor* 1))
    (let ((lock (graph-db::make-tried-lock "test"))
          (shared 0)
          (ran (list 0)))
      (is-true
       (%tl-threads
        8 (lambda (i)
            (let ((graph-db:*lock-tries* (if (evenp i) 0 20000)))
              (dotimes (k 1500)
                (handler-case
                    (sb-ext:with-timeout (if (zerop (mod k 7)) 0.0003 10)
                      (graph-db::with-tried-lock (lock)
                        (let ((seen shared))
                          (%tl-spin 300)
                          (setf shared (1+ seen)))
                        (sb-ext:atomic-incf (car ran))))
                  (sb-ext:timeout () nil)))))
        :timeout 120))
      ;; Two holders at once would lose a count of SHARED; a time limit
      ;; may cut a take after it.
      (is (plusp (car ran)))
      (is (>= shared (car ran)) "~D takes, ~D counted" shared (car ran))
      (is (plusp (graph-db::tried-lock-lapsed lock)))
      (is-true (%tl-clean-p lock)))))

;;; From the review of the lapse (GH #10063).

#+sbcl
(test a-release-wakes-the-take-the-lock-is-kept-for
  "The lock is kept for a take that is not the oldest in the queue, as it
is once an older one's lapse is over.  A release wakes that take, whose
own look is out of reach."
  (%tl-with ((graph-db::*lock-look* 30) (graph-db::*lock-keep* 30))
    (%tl-noting-waits
      (let ((lock (graph-db::make-tried-lock "test"))
            (wait (list nil))
            (got nil) (sleeper nil))
        (%tl-with-fake-sleeper (older lock)
          (graph-db::with-tried-lock (lock)
            (setf sleeper
                  (bt:make-thread
                   (lambda ()
                     (let ((graph-db:*lock-tries* 0)
                           (*tl-wait* wait))
                       (graph-db::with-tried-lock (lock)
                         (setf got t))))))
            (is-true (%tl-sleeping lock 2))
            (%tl-reserve lock (car wait)))
          (loop repeat 600 until got do (sleep 0.005))
          (is-true got "the release woke the take it was kept for")
          (is-false (graph-db::lock-wait-lapsed older)))
        (is-true (%tl-join sleeper))))))

#+sbcl
(test a-lapse-wakes-the-next-sleeper-too
  "The thread that withdraws a reservation may not take the lock itself (a
time limit, a stop): the next sleeper is woken at the lapse."
  (%tl-with ((graph-db::*lock-look* 30) (graph-db::*lock-keep* 0.3))
    (let ((lock (graph-db::make-tried-lock "test"))
          (got nil) (sleeper nil))
      (%tl-with-fake-sleeper (stopped lock)
        (%tl-reserve lock stopped)
        (setf sleeper
              (bt:make-thread
               (lambda ()
                 (let ((graph-db:*lock-tries* 0))
                   (graph-db::with-tried-lock (lock)
                     (setf got t))))))
        (is-true (%tl-sleeping lock 2))
        (sleep 0.35)
        (is-false got)
        (is-false (graph-db::%reserved-for-another-p lock) "it lapsed")
        (loop repeat 600 until got do (sleep 0.005))
        (is-true got "the sleeper behind was woken, and the lock is free")
        (is-true (%tl-join sleeper))))))

#+sbcl
(test a-lock-let-go-unrun-wakes-the-take-it-is-kept-for
  "A thread takes the mutex, finds the lock kept for another, and lets go
without running: that release wakes, as any other."
  (%tl-with ((graph-db::*lock-keep* nil))
    (let* ((lock (graph-db::make-tried-lock "test"))
           (look (fdefinition 'graph-db::%reserved-for-another-p))
           (looks 0) (taker nil) (thread nil) (ran nil))
      (%tl-with-fake-sleeper (kept lock)
        (%tl-reserve lock kept)
        (unwind-protect
             (progn
               (setf (fdefinition 'graph-db::%reserved-for-another-p)
                     (lambda (lock)
                       ;; The taker's first look is the one before the
                       ;; take.
                       (if (eq taker sb-thread:*current-thread*)
                           (and (< 1 (incf looks)) (funcall look lock))
                           (funcall look lock))))
               (setf thread
                     (bt:make-thread
                      (lambda ()
                        (setf taker sb-thread:*current-thread*)
                        (let ((graph-db:*lock-tries* 0))
                          (graph-db::with-tried-lock (lock)
                            (setf ran t))))))
               (is-true (%tl-sleeping lock 2) "it let go, and sleeps")
               (is-false ran)
               (is-true (graph-db::lock-wait-woken kept))
               (is (= 1 (sb-thread:semaphore-count
                         (graph-db::lock-wait-semaphore kept))))
               (%tl-reserve lock nil)
               (is-true (%tl-join thread))
               (is-true ran))
          (setf (fdefinition 'graph-db::%reserved-for-another-p) look))))))

#+sbcl
(test a-limit-that-is-no-number-is-no-limit
  "Not an error under the mutex, which would leave it held."
  (%tl-with ((graph-db::*lock-keep* :forever))
    (let ((lock (graph-db::make-tried-lock "test")))
      (%tl-with-fake-sleeper (wait lock)
        (%tl-reserve lock wait :ago 1000)
        (is-true (handler-case (graph-db::%reserved-for-another-p lock)
                   (error () :signalled)))
        (is (eq t (handler-case (graph-db::%reserved-for-another-p lock)
                    (error () :signalled))))
        (is-false (graph-db::lock-wait-lapsed wait))))))
