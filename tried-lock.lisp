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

(defvar *processors-online* nil
  "When a number, what PROCESSORS-ONLINE answers: for tests.")

(defun processors-online ()
  "The processors this machine has online, 1 when that cannot be asked.
The machine's, not those this process may run on: a process pinned to
fewer sets *LOCK-TRIES* to 0 (GH #10063).  Asked each time: a saved
image may start on another machine."
  (or *processors-online*
      (let ((count (ignore-errors
                    (cffi:foreign-funcall
                     "sysconf"
                     ;; _SC_NPROCESSORS_ONLN: glibc and musl, Darwin.
                     :int #+graph-db-posix-linux 84
                          #-graph-db-posix-linux 58
                     :long))))
        (if (and (integerp count) (plusp count)) count 1))))

(defstruct (tried-lock (:constructor %make-tried-lock (mutex)))
  "A recursive lock, MUTEX; in the car of TRYING how many threads are
trying for it now; and in COUNTS how often it was got by trying, and by
sleeping, when it was not free."
  mutex
  (trying (list 0))
  (counts (list 0 0)))

(defun make-tried-lock (name)
  (%make-tried-lock (make-recursive-lock name)))

(defun tried-lock-tries (lock)
  "How many times LOCK was got by trying.  0 where nothing tries."
  (first (tried-lock-counts lock)))

(defun tried-lock-sleeps (lock)
  "How many times a thread slept on LOCK to get it.  0 where nothing
tries: the plain lock does not say."
  (second (tried-lock-counts lock)))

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
        (counted nil))
    (flet ((grab (by-trying)
             ;; No interrupt between the grab and the protected call.
             (sb-sys:without-interrupts
               (when (sb-thread:grab-mutex mutex :waitp nil)
                 (when by-trying
                   (sb-ext:atomic-decf (car trying))
                   (setf counted nil)
                   (sb-ext:atomic-incf (car counts)))
                 (return-from call-with-tried-lock
                   (unwind-protect
                        (sb-sys:with-local-interrupts (funcall function))
                     (sb-thread:release-mutex mutex))))))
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
      (sb-ext:atomic-incf (car (cdr counts)))
      (with-recursive-lock-held (mutex)
        (funcall function)))))

(defmacro with-tried-lock ((lock) &body body)
  "BODY with LOCK, a TRIED-LOCK, held."
  `(call-with-tried-lock ,lock (lambda () ,@body)))
