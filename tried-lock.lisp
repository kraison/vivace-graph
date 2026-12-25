(in-package :graph-db)

;;;; A recursive lock that a thread tries for before it sleeps on it.
;;;;
;;;; A thread woken from a sleep on a lock runs cold, and is then the one
;;;; holding it: 16 writers made a third of one writer's commits (GH
;;;; #10056, and docs/superpowers/specs/
;;;; 2026-12-24-durable-commit-log-design.md, section 10).  SBCL only
;;;; until it is measured elsewhere; there it is the plain lock.

(defvar *lock-tries* 20000
  "How many times a thread tries for a TRIED-LOCK before it sleeps on it.
0 or NIL: it sleeps at once.  The value GH #10056 was measured with.")

(defvar *lock-triers* 2
  "How many threads may try for one TRIED-LOCK at a time; the others
sleep.  With more, writers on a machine with no free core were slower
than with the plain lock (GH #10056).  0 or NIL: nobody tries.")

(defvar *lock-patience* 2
  "A take asleep on a TRIED-LOCK is handed the lock once it has been passed
more than this many times the threads that were waiting when it went to
sleep (GH #10063), and never fewer than *LOCK-PATIENCE-FLOOR*.  Most
sleepers wait all of it: 4 made the longest wait 2.3 times the plain
lock's.")

(defvar *lock-patience-floor* 8
  "The least patience of a sleeping take, in turns.")

(defvar *lock-look* 0.05
  "Seconds after which a sleeper that was not woken tries again by itself:
a guard, and what covers code that takes the mutex in the plain way.")

(defvar *lock-keep* 0.01
  "Seconds a TRIED-LOCK is kept for the sleeper it was handed to.  After
that a thread that looks withdraws the reservation: a sleeper stopped in
the debugger holds nobody up (GH #10063).  NIL, or anything but a real
number: no limit.  Read on a clock of 1 to 10 ms steps: 0 is \"at the
next step\".")

(defvar *processors-online* nil
  "When a number, what PROCESSORS-ONLINE answers: for tests.")

(defun processors-online ()
  "The processors this machine has online, 1 when that cannot be asked.
The machine's, not those this process may run on: a process pinned to
fewer sets *LOCK-TRIES* to 0 (GH #10063).  Asked each time: a saved
image may start on another machine."
  (or *processors-online*
      (let ((count (ignore-errors
                    #+win32
                    (cffi:foreign-funcall "GetActiveProcessorCount"
                                          :uint16 #xffff ; every group
                                          :uint32)
                    #-win32
                    (cffi:foreign-funcall
                     "sysconf"
                     ;; _SC_NPROCESSORS_ONLN: glibc and musl, Darwin.
                     :int #+graph-db-posix-linux 84
                          #-graph-db-posix-linux 58
                     :long))))
        (if (and (integerp count) (plusp count)) count 1))))

;;; The lock of GH #10063: docs/superpowers/specs/
;;; 2026-12-24-fair-tried-lock-design.md, checked as docs/tla/
;;; TriedLock.tla.  The mutex stays the lock.  RESERVED, when set, is the
;;; sleeping take that alone may run under it next.

(defstruct (lock-wait (:constructor make-lock-wait (thread joined patience)))
  "One take asleep on a TRIED-LOCK: its THREAD, the lock's turn count when
it JOINED, how often it may be passed (PATIENCE), what it sleeps on,
whether it was WOKEN and has not looked since, whether it is still
QUEUED, and whether its reservation LAPSED and it has not looked since."
  thread
  joined
  patience
  (semaphore #+sbcl (sb-thread:make-semaphore) #-sbcl nil)
  (woken nil)
  (queued t)
  (lapsed nil))

(defstruct (tried-lock (:constructor %make-tried-lock (mutex)))
  "A recursive lock, MUTEX; in the car of TRYING how many threads are
trying for it now; in COUNTS how often it was got by trying and by
sleeping, when it was not free, how often it was kept for a sleeper, and
how often that lapsed.  META guards QUEUE (the takes asleep, oldest
first), RESERVED with its time RESERVED-AT, and the car of SLEEPING, the
queue's length; the car of TURN-CELL is the holder's."
  mutex
  (trying (list 0))
  (counts (list 0 0 0 0))
  (meta #+sbcl (sb-thread:make-mutex :name "tried lock queue") #-sbcl nil)
  (turn-cell (list 0))
  (queue '())
  (sleeping (list 0))
  (reserved nil)
  (reserved-at 0))

(defun make-tried-lock (name)
  (%make-tried-lock (make-recursive-lock name)))

(defun tried-lock-tries (lock)
  "How many times LOCK was got by trying.  0 where nothing tries."
  (first (tried-lock-counts lock)))

(defun tried-lock-sleeps (lock)
  "How many times a thread slept on LOCK to get it.  0 where nothing
tries: the plain lock does not say."
  (second (tried-lock-counts lock)))

(defun tried-lock-handed (lock)
  "How many times LOCK was kept for a sleeper that had been passed more
than its patience."
  (third (tried-lock-counts lock)))

(defun tried-lock-lapsed (lock)
  "How many times LOCK, kept for a sleeper, was not taken by it within
*LOCK-KEEP*."
  (fourth (tried-lock-counts lock)))

(defun tried-lock-turns (lock)
  "How many times LOCK was taken by a thread that did not hold it."
  (car (tried-lock-turn-cell lock)))

#+sbcl
(progn

(defmacro with-lock-meta ((lock) &body body)
  "BODY with LOCK's META held and no interrupt: a handler that ran here
and took LOCK would find META its own thread's (GH #10063, the review)."
  `(sb-sys:without-interrupts
     (sb-thread:with-mutex ((tried-lock-meta ,lock))
       ,@body)))

(declaim (notinline %reserved-for-another-p)) ; a test swaps it
(defun %reserved-for-another-p (lock)
  "Is LOCK kept for a take of another thread?  A reservation older than
*LOCK-KEEP* is withdrawn by this look, and the answer is no."
  (let ((wait (tried-lock-reserved lock)))
    (and wait
         (not (eq (lock-wait-thread wait) sb-thread:*current-thread*))
         (not (%lapse-if-due lock wait)))))

(defun %oldest (lock)
  "The oldest take asleep on LOCK that a release looks at: not one whose
reservation lapsed.  The caller holds META."
  (find-if-not #'lock-wait-lapsed (tried-lock-queue lock)))

(defun %wake (wait)
  "Wake WAIT's thread to look, unless it is awake to look already.  The
caller holds META."
  (unless (lock-wait-woken wait)
    (setf (lock-wait-woken wait) t)
    (sb-thread:signal-semaphore (lock-wait-semaphore wait))))

(defun %wake-next (lock)
  "Wake the take LOCK is kept for, which need not be the oldest once an
older one's lapse is over; with none, the oldest that a release looks
at.  The caller holds META."
  (let ((wait (or (tried-lock-reserved lock) (%oldest lock))))
    (when wait (%wake wait))))

(defun %wake-after-release (lock)
  "LOCK's mutex was freed by this thread: wake whoever is next.  This look
must see a sleeper that joined and did not see the release."
  (sb-thread:barrier (:memory))
  (when (plusp (car (tried-lock-sleeping lock)))
    (with-lock-meta (lock)
      (%wake-next lock))))

(defun %lock-keep ()
  "*LOCK-KEEP* when it is a limit."
  (let ((keep *lock-keep*))
    (and (realp keep) keep)))

(defun %lapse-if-due (lock wait)
  "LOCK is kept for WAIT.  If that is older than *LOCK-KEEP*, withdraw it:
WAIT is woken, to look when its thread goes on, and until it has looked a
release passes it over (the spec's section 13).  => whether it lapsed."
  (flet ((due ()
           (let ((keep (%lock-keep)))
             (and keep
                  (> (- (get-internal-real-time)
                        (tried-lock-reserved-at lock))
                     (* keep internal-time-units-per-second))))))
    (when (due)
      (with-lock-meta (lock)
        (when (and (eq wait (tried-lock-reserved lock)) (due))
          (setf (lock-wait-lapsed wait) t
                (tried-lock-reserved lock) nil)
          (incf (fourth (tried-lock-counts lock)))
          (%wake wait)
          ;; This thread may not go on to take the lock.
          (%wake-next lock)
          t)))))

;; Tests swap these two: see mmap.lisp for ECL.
(declaim (notinline %join-lock-queue %leave-lock-queue))
(defun %join-lock-queue (lock)
  "Put a take of this thread at the end of LOCK's queue.  => its LOCK-WAIT"
  (prog1
      (with-lock-meta (lock)
        (let* ((waiting (+ 1 (car (tried-lock-trying lock))
                           (car (tried-lock-sleeping lock))))
               (wait (make-lock-wait sb-thread:*current-thread*
                                     (tried-lock-turns lock)
                                     (max (or *lock-patience-floor* 0)
                                          (* (or *lock-patience* 0)
                                             waiting)))))
          (setf (tried-lock-queue lock)
                (append (tried-lock-queue lock) (list wait)))
          (incf (car (tried-lock-sleeping lock)))
          wait))
    ;; The try that follows must see a release that did not see this.
    (sb-thread:barrier (:memory))))

(defun %unqueue (lock wait)
  "Take WAIT out of LOCK's queue, and its reservation with it.  The caller
holds META."
  (when (lock-wait-queued wait)
    (setf (tried-lock-queue lock) (remove wait (tried-lock-queue lock))
          (lock-wait-queued wait) nil)
    (decf (car (tried-lock-sleeping lock)))
    (when (eq wait (tried-lock-reserved lock))
      (setf (tried-lock-reserved lock) nil))))

(defun %leave-lock-queue (lock wait)
  "WAIT leaves LOCK's queue without the lock, and the next oldest sleeper
is woken to look: WAIT may have been given a wake or the reservation, or
have been woken and not have looked yet.  The next release reserves, if
that one is owed it."
  (with-lock-meta (lock)
    (%unqueue lock wait)
    (%wake-next lock)))

(defun %let-go (lock mutex)
  "Free MUTEX, LOCK's, which this thread holds.  First the lock is kept for
the oldest sleeper, if that was passed more than its patience; the queue
is looked at again once the mutex is free, to wake: so no wake is lost
to a sleeper that joins meanwhile (the spec's section 3)."
  ;; Whatever the bookkeeping signals, the mutex is freed.
  (unwind-protect
       (when (plusp (car (tried-lock-sleeping lock)))
         (with-lock-meta (lock)
           (let ((head (%oldest lock)))
             (when (and head
                        (null (tried-lock-reserved lock))
                        (> (- (tried-lock-turns lock)
                              (lock-wait-joined head))
                           (lock-wait-patience head)))
               (setf (tried-lock-reserved-at lock) (get-internal-real-time)
                     (tried-lock-reserved lock) head)
               (incf (third (tried-lock-counts lock)))))))
    (sb-thread:release-mutex mutex))
  (%wake-after-release lock))

) ; #+sbcl

(declaim (notinline call-with-tried-lock))
(defun call-with-tried-lock (lock function)
  "Call FUNCTION with LOCK, a TRIED-LOCK, held.  A thread that holds it
already goes straight on.  => FUNCTION's values."
  #-sbcl
  (with-recursive-lock-held ((tried-lock-mutex lock))
    (funcall function))
  #+sbcl
  (let ((mutex (tried-lock-mutex lock))
        (trying (tried-lock-trying lock))
        (counts (tried-lock-counts lock))
        (counted nil)
        (wait nil))
    (macrolet ((run ()
                 ;; With the mutex, and inside WITHOUT-INTERRUPTS as
                 ;; written: no interrupt comes between the take and the
                 ;; protected call.
                 `(return-from call-with-tried-lock
                    (unwind-protect
                         (progn
                           (when wait
                             (with-lock-meta (lock)
                               (%unqueue lock wait)))
                           (incf (car (tried-lock-turn-cell lock)))
                           (sb-sys:with-local-interrupts
                             (funcall function)))
                      (%let-go lock mutex)))))
      (labels ((grab (by-trying)
                ;; Look, take, look again: a lock that was reserved in
                ;; between is let go and nothing runs under it.
                (unless (%reserved-for-another-p lock)
                  (sb-sys:without-interrupts
                    (when (sb-thread:grab-mutex mutex :waitp nil)
                      (cond ((%reserved-for-another-p lock)
                             (sb-thread:release-mutex mutex)
                             (%wake-after-release lock))
                            (t
                             (when by-trying
                               (sb-ext:atomic-decf (car trying))
                               (setf counted nil)
                               (sb-ext:atomic-incf (car counts)))
                             (run)))))))
              (join-the-triers ()
                ;; One core is left for the thread that holds the lock.
                (let ((most (min (or *lock-triers* 0)
                                 (1- (processors-online)))))
                  (sb-sys:without-interrupts
                    (loop for now = (car trying)
                          while (< now most)
                          do (when (eql now (sb-ext:compare-and-swap
                                             (car trying) now (1+ now)))
                               (return (setf counted t))))))))
       (when (sb-thread:holding-mutex-p mutex)
         (return-from call-with-tried-lock (funcall function)))
       (grab nil)
       ;; The count goes down again whatever ends the trying: no
       ;; interrupt between the two.
       (sb-sys:without-interrupts
         (unwind-protect
              (when (join-the-triers)
                (sb-sys:with-local-interrupts
                  (loop repeat (or *lock-tries* 0)
                        do (sb-ext:spin-loop-hint)
                           (grab t))))
           (when counted
             (sb-ext:atomic-decf (car trying)))))
       ;; Asleep: in the queue first, then one more try, then the wait.
       (sb-ext:atomic-incf (car (cdr counts)))
       (sb-sys:without-interrupts
         (unwind-protect
              (progn
                (setf wait (%join-lock-queue lock))
                (sb-sys:with-local-interrupts
                  (loop
                    ;; This look makes a lapsed take a sleeper again.
                    (when (lock-wait-lapsed wait)
                      (with-lock-meta (lock)
                        (setf (lock-wait-lapsed wait) nil)))
                    (grab nil)
                    (cond
                      ((eq wait (tried-lock-reserved lock))
                       ;; It is kept for this take: wait in the mutex,
                       ;; for as long as it is kept.  Got late, the lock
                       ;; may be kept for another by now.
                       (sb-sys:without-interrupts
                         (when (sb-sys:allow-with-interrupts
                                 (sb-thread:grab-mutex
                                  mutex :timeout (%lock-keep)))
                           (cond ((%reserved-for-another-p lock)
                                  (sb-thread:release-mutex mutex)
                                  (%wake-after-release lock))
                                 (t (run))))))
                      (t
                       (sb-thread:wait-on-semaphore
                        (lock-wait-semaphore wait) :timeout *lock-look*)
                       (with-lock-meta (lock)
                         (setf (lock-wait-woken wait) nil)))))))
           (when (and wait (lock-wait-queued wait))
             (%leave-lock-queue lock wait))))))))

(defmacro with-tried-lock ((lock) &body body)
  "BODY with LOCK, a TRIED-LOCK, held."
  `(call-with-tried-lock ,lock (lambda () ,@body)))
