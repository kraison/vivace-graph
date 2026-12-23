(in-package :graph-db)

;;;; Custom read-write lock for SBCL / LispWorks / ECL.
;;;; (CCL is excluded in graph-db.asd and uses ccl:make-read-write-lock
;;;; behind a reader gate in utilities.lisp, GH #118.)
;;;;
;;;; Scaling design — targeted wakeup (fix #3):
;;;;   The lock keeps a FIFO writer-queue plus a count of active readers.  To
;;;;   avoid the O(N^2) thundering herd of the old "broadcast everyone on every
;;;;   write release" scheme, each queued writer carries its OWN private wake
;;;;   semaphore, and readers share a single condition variable:
;;;;     * On write release, if a writer is queued we signal EXACTLY the front
;;;;       writer's semaphore (one wakeup, FIFO).  A semaphore is level-triggered,
;;;;       so a signal that lands before the writer parks is not lost.
;;;;     * If no writer is queued, we broadcast the reader cv once, letting all
;;;;       waiting readers proceed together (O(R) once, never O(N^2)); with no
;;;;       reader parked we don't, for it is a system call (GH #664).
;;;;   The per-lock `semaphore' slot is unchanged: it is the "readers have
;;;;   drained" signal that the single ACTIVE writer waits on while readers exit.
;;;;
;;;; Reader eligibility is unchanged from the original: a reader proceeds iff
;;;; there is no active writer ((null lock-writer)).  This change alters only HOW
;;;; waiters are woken, never WHO may proceed.
;;;;
;;;; Old ECL (no :graph-db-ecl-modern-mp) keeps the (sleep 0.001) poll fallback
;;;; byte-for-byte: no waker is created, the reader cv is never touched, writers
;;;; and readers poll lock-writer / lock-readers exactly as before (works around
;;;; ECL 21.2.1 mp:wait-on-semaphore / condition-variable bugs).

(defun print-rw-lock (lock stream depth)
  (declare (ignore depth))
  (print-unreadable-object (lock stream :type t :identity t)
    (format stream "W: ~A, R: ~A"
            (lock-writer lock) (lock-readers lock))))

;;; ---------------------------------------------------------------------------
;;; Per-writer wake token.  One is created per acquire-write-lock call (never
;;; reused), so its waker is signalled at most once and waited on at most once.
;;; On old ECL the waker is NIL (poll path; ww-signal / ww-wait are never called).
;;; ---------------------------------------------------------------------------

(defstruct (writer-wait (:conc-name ww-))
  (thread nil)
  (waker #+sbcl      (sb-thread:make-semaphore)
         #+lispworks (mp:make-semaphore)
         #+(and ecl graph-db-ecl-modern-mp) (mp:make-semaphore)
         #+(and ecl (not graph-db-ecl-modern-mp)) nil))

(declaim (inline ww-signal ww-wait))

(defun ww-signal (ww)
  "Wake the single writer waiting on WW (modern impls only)."
  (declare (ignorable ww))
  #+sbcl      (sb-thread:signal-semaphore (ww-waker ww))
  #+lispworks (mp:semaphore-release (ww-waker ww))
  #+(and ecl graph-db-ecl-modern-mp) (mp:signal-semaphore (ww-waker ww))
  #+(and ecl (not graph-db-ecl-modern-mp)) nil)

(defun ww-wait (ww)
  "Block until WW's waker is signalled (modern impls only)."
  (declare (ignorable ww))
  #+sbcl      (sb-thread:wait-on-semaphore (ww-waker ww))
  #+lispworks (mp:semaphore-acquire (ww-waker ww))
  #+(and ecl graph-db-ecl-modern-mp) (mp:wait-on-semaphore (ww-waker ww))
  #+(and ecl (not graph-db-ecl-modern-mp)) nil)

;;; ---------------------------------------------------------------------------
;;; The lock.
;;; ---------------------------------------------------------------------------

(defstruct (rw-lock
             (:conc-name lock-)
             (:print-function print-rw-lock)
             (:predicate rw-lock-p))
  #+sbcl(lock (sb-thread:make-mutex) :type sb-thread:mutex)
  #+lispworks(lock (mp:make-lock) :type mp:lock)
  #+ecl(lock (mp:make-lock))
  (readers 0 :type integer)
  ;; "Readers have drained" signal that the ACTIVE writer waits on.  Unchanged.
  #+sbcl (semaphore (sb-thread:make-semaphore) :type sb-thread:semaphore)
  #+lispworks (semaphore (mp:make-semaphore) :type mp:semaphore)
  #+ecl (semaphore (mp:make-semaphore))
  ;; FIFO of WRITER-WAIT entries (thread + private waker).  enqueue / dequeue /
  ;; queue-front / empty-queue-p semantics unchanged; entries carry a waker now.
  (writer-queue (make-empty-queue) :type queue)
  (writer nil)
  ;; Reader condition variable: broadcast ONCE on the writer->free transition
  ;; when no writer is queued and a reader may be parked.  Modern impls only;
  ;; old ECL polls and never uses it.
  #+lispworks (reader-cv (mp:make-condition-variable) :type mp:condition-variable)
  #+sbcl (reader-cv (sb-thread:make-waitqueue) :type sb-thread:waitqueue)
  #+(and ecl graph-db-ecl-modern-mp) (reader-cv (mp:make-condition-variable))
  ;; True when a reader may be parked on READER-CV.  A flag and not a count:
  ;; an interrupted reader may unwind without LOCK, so it could not count
  ;; itself out (GH #664).
  (readers-parked-p nil))

(defun %next-in-queue-p (rw-lock thread)
  ;; Callers must already hold (lock-lock rw-lock).
  (and (not (empty-queue-p (lock-writer-queue rw-lock)))
       (eq thread (ww-thread (queue-front (lock-writer-queue rw-lock))))))

(defun %lock-unused-p (rw-lock &optional reading-p)
  ;; Callers must already hold (lock-lock rw-lock).  READING-P: the
  ;; caller's own read lock is the one reader (GH #616).  Not the drain
  ;; semaphore's count: a writer can leave a signal there (GH #615).
  (and (= (if reading-p 1 0) (lock-readers rw-lock))
       (null (lock-writer rw-lock))
       (empty-queue-p (lock-writer-queue rw-lock))))

;;; ---------------------------------------------------------------------------
;;; Per-impl wakeup / wait primitives (caller holds lock-lock unless noted).
;;; ---------------------------------------------------------------------------

(defun %reader-wait (rw-lock)
  "Block the current reader on the reader cv (caller holds lock-lock).
Modern impls only; old ECL never calls this (it spin-sleeps instead)."
  (declare (ignorable rw-lock))
  #+(or sbcl lispworks graph-db-ecl-modern-mp)
  (setf (lock-readers-parked-p rw-lock) t)
  #+sbcl      (sb-thread:condition-wait (lock-reader-cv rw-lock) (lock-lock rw-lock))
  #+lispworks (mp:condition-variable-wait (lock-reader-cv rw-lock) (lock-lock rw-lock))
  #+(and ecl graph-db-ecl-modern-mp)
  (mp:condition-variable-wait (lock-reader-cv rw-lock) (lock-lock rw-lock))
  #+(and ecl (not graph-db-ecl-modern-mp)) nil)

(defun %wake-next-writer (rw-lock)
  "Signal EXACTLY the front queued writer (caller holds lock-lock; queue non-empty).
Old ECL: the front writer polls, so nothing to signal."
  (declare (ignorable rw-lock))
  #+(or sbcl lispworks graph-db-ecl-modern-mp)
  (ww-signal (queue-front (lock-writer-queue rw-lock)))
  #+(and ecl (not graph-db-ecl-modern-mp)) nil)

;; NOTINLINE so a test can count its calls with an FDEFINITION swap: ECL
;; compiles a same-file call directly (see %MUNMAP-OR-WARN, mmap.lisp).
(declaim (notinline %broadcast-readers))

(defun %broadcast-readers (rw-lock)
  "Wake every reader parked on the reader cv (caller holds lock-lock).  A
system call, even when none is parked.  Old ECL: readers poll."
  (declare (ignorable rw-lock))
  #+sbcl      (sb-thread:condition-broadcast (lock-reader-cv rw-lock))
  #+lispworks (mp:condition-variable-broadcast (lock-reader-cv rw-lock))
  #+(and ecl graph-db-ecl-modern-mp)
  (mp:condition-variable-broadcast (lock-reader-cv rw-lock))
  #+(and ecl (not graph-db-ecl-modern-mp)) nil)

(defun %wake-all-readers (rw-lock)
  "Wake the readers, if any may be parked (caller holds lock-lock; no
writer queued)."
  (when (lock-readers-parked-p rw-lock)
    (%broadcast-readers rw-lock)
    ;; Last: unwound before this, the next release wakes them (GH #664).
    (setf (lock-readers-parked-p rw-lock) nil)))

(defun %wait-for-readers-to-drain (rw-lock)
  "We are the active writer; block until the remaining readers exit.  A
wake-up is checked against the count: a writer unwound while it waited
leaves the signal meant for it (GH #575)."
  #+(or sbcl lispworks graph-db-ecl-modern-mp)
  (loop
     (with-recursive-lock-held ((lock-lock rw-lock))
       (when (eql 0 (lock-readers rw-lock))
         (return)))
     #+lispworks (mp:semaphore-acquire (lock-semaphore rw-lock))
     #+sbcl      (sb-thread:wait-on-semaphore (lock-semaphore rw-lock))
     #+(and ecl graph-db-ecl-modern-mp)
     (mp:wait-on-semaphore (lock-semaphore rw-lock)))
  ;; Old ECL: mp:wait-on-semaphore blocked indefinitely on 21.2.1 under load,
  ;; so poll lock-readers instead.
  #+(and ecl (not graph-db-ecl-modern-mp))
  (loop
     (with-recursive-lock-held ((lock-lock rw-lock))
       (when (= 0 (lock-readers rw-lock))
         (return)))
     (sleep 0.001)))

;;; ---------------------------------------------------------------------------
;;; Read lock.
;;; ---------------------------------------------------------------------------

(defun %decrement-readers (rw-lock)
  "Caller holds lock-lock. Decrements lock-readers, and if it reaches 0 and a writer is parked, signals lock-semaphore."
  (when (eql 0 (decf (lock-readers rw-lock)))
    (when (lock-writer rw-lock)
      #+sbcl (sb-thread:signal-semaphore (lock-semaphore rw-lock))
      #+lispworks (mp:semaphore-release (lock-semaphore rw-lock))
      #+graph-db-ecl-modern-mp (mp:signal-semaphore (lock-semaphore rw-lock)))))

(defun release-read-lock (rw-lock)
  (with-recursive-lock-held ((lock-lock rw-lock))
    (assert (not (eql 0 (lock-readers rw-lock))))
    (%decrement-readers rw-lock)))

(defun acquire-read-lock (rw-lock &key (max-tries 1000))
  (declare (ignore max-tries))
  ;; A reader proceeds iff there is no active writer.  Modern impls block on the
  ;; reader cv while a writer holds the lock; old ECL spin-sleeps outside it.
  (loop
     (with-recursive-lock-held ((lock-lock rw-lock))
       (when (null (lock-writer rw-lock))
         (incf (lock-readers rw-lock))
         (return-from acquire-read-lock rw-lock))
       ;; Writer active: modern impls park on the reader cv (re-acquires the
       ;; lock on wake, then we re-test); old ECL falls through to the sleep.
       #+(or sbcl lispworks graph-db-ecl-modern-mp) (%reader-wait rw-lock))
     #+(and ecl (not graph-db-ecl-modern-mp)) (sleep 0.001)))

(defmacro with-read-lock ((rw-lock) &body body)
  (let ((lock-var (gensym "LOCK"))
        (acquired-var (gensym "ACQUIRED")))
    `(let ((,lock-var ,rw-lock)
           (,acquired-var nil))
       (unwind-protect
            (progn
              (setf ,acquired-var (acquire-read-lock ,lock-var))
              (if (rw-lock-p ,acquired-var)
                  (progn ,@body)
                  (error "Unable to get rw-lock: ~A" ,lock-var)))
         (when ,acquired-var
           (release-read-lock ,lock-var))))))

;;; ---------------------------------------------------------------------------
;;; Write lock.
;;; ---------------------------------------------------------------------------

(defun release-write-lock (rw-lock &key reading-p)
  (with-recursive-lock-held ((lock-lock rw-lock))
    (if (%next-in-queue-p rw-lock (current-thread))
        (dequeue (lock-writer-queue rw-lock))
        (error "Cannot release lock I don't own!"))
    (if (%next-in-queue-p rw-lock (current-thread))
        ;; Recursive ownership: another entry of ours is still at the front.
        nil
        (progn
          (setf (lock-writer rw-lock) nil)
          (when reading-p
            ;; Downgrade: we revert to holding a read lock.
            (incf (lock-readers rw-lock)))
          ;; Targeted wakeup: hand off to exactly the next writer, or release
          ;; all readers if none is queued.
          (if (empty-queue-p (lock-writer-queue rw-lock))
              (%wake-all-readers rw-lock)
              (%wake-next-writer rw-lock))))))

(defun acquire-write-lock (rw-lock &key (max-tries 1000) reading-p (wait-p t))
  (declare (ignore max-tries))
  (let ((self (current-thread))
        (my-entry nil)
        (acquired-p nil))
    (declare (ignorable my-entry))
    (unwind-protect
         (progn
           (with-recursive-lock-held ((lock-lock rw-lock))
             (cond
               ;; Recursive re-acquire by the active writer: push a fresh entry on the
               ;; FRONT so queue-front identity stays = self, and return immediately.
               ((and (%next-in-queue-p rw-lock self)
                     (eq (lock-writer rw-lock) self))
                (enqueue-front (lock-writer-queue rw-lock)
                               (make-writer-wait :thread self))
                (setf acquired-p t)
                (return-from acquire-write-lock rw-lock))
               ;; Blocking acquire: enqueue our entry and fall through to the wait loop.
               (wait-p
                (when reading-p
                  ;; Fix for #76: Decrement read lock immediately on enqueue so we
                  ;; don't hold lock-readers > 0 while waiting behind other writers.
                  (%decrement-readers rw-lock))
                (setf my-entry (make-writer-wait :thread self))
                (enqueue (lock-writer-queue rw-lock) my-entry))
               ;; Non-blocking try (:wait-p nil): take it iff the lock is idle.
               (t
                (if (%lock-unused-p rw-lock reading-p)
                    (progn
                      (when reading-p
                        ;; Before we are the writer: no drain signal.
                        (%decrement-readers rw-lock))
                      (enqueue (lock-writer-queue rw-lock)
                               (make-writer-wait :thread self))
                      (setf (lock-writer rw-lock) self)
                      (setf acquired-p t)
                      (return-from acquire-write-lock rw-lock))
                    (return-from acquire-write-lock nil)))))
           ;; --- Wait loop (reached only on the wait-p path; my-entry is set). ---
           (loop
              (when (eq (lock-writer rw-lock) self)
                (setf acquired-p t)
                (return-from acquire-write-lock rw-lock))
              (let ((internal-wait-p nil)
                    (park-on-waker nil))
                (declare (ignorable park-on-waker))
                (handler-case
                    (with-recursive-lock-held ((lock-lock rw-lock))
                      (if (and (null (lock-writer rw-lock))
                               (%next-in-queue-p rw-lock self))
                          ;; Our turn: become the active writer.
                          (progn
                            (setf (lock-writer rw-lock) self)
                            (unless (eql 0 (lock-readers rw-lock))
                              (setf internal-wait-p t)))
                          ;; Not our turn yet: park on OUR private waker (modern) or
                          ;; spin-sleep (old ECL).
                          (progn
                            #+(or sbcl lispworks graph-db-ecl-modern-mp)
                            (setf park-on-waker t))))
                  (error (c)
                    (log:error "Got error ~A while acquiring write lock ~A"
                               c rw-lock)))
                (cond
                  (internal-wait-p
                   ;; We are the writer; block until the remaining readers drain.
                   (%wait-for-readers-to-drain rw-lock))
                  #+(or sbcl lispworks graph-db-ecl-modern-mp)
                  (park-on-waker
                   ;; Block on our private semaphore until release signals exactly us.
                   (ww-wait my-entry))
                  ;; Old ECL: didn't become writer this round; sleep before retrying.
                  #+(and ecl (not graph-db-ecl-modern-mp))
                  (t (sleep 0.001))))))
      ;; Fix for #74: If acquire unwinds without completing, clean up queue & hand off signal
      (unless acquired-p
        (when my-entry
          (let ((read-later nil))
            (with-recursive-lock-held ((lock-lock rw-lock))
              (let ((was-front (%next-in-queue-p rw-lock self)))
                (queue-remove (lock-writer-queue rw-lock) my-entry)
                ;; Unwound as the active writer, while readers drained:
                ;; give the lock back, or every later reader waits for a
                ;; writer that is gone (GH #575).
                (when (eq (lock-writer rw-lock) self)
                  (setf (lock-writer rw-lock) nil))
                (when reading-p
                  ;; Give back the read lock the upgrade gave up: at once
                  ;; while other readers hold any writer off, else as a
                  ;; reader takes one (GH #617).
                  (if (plusp (lock-readers rw-lock))
                      (incf (lock-readers rw-lock))
                      (setf read-later t)))
                (when was-front
                  (if (empty-queue-p (lock-writer-queue rw-lock))
                      (%wake-all-readers rw-lock)
                      (%wake-next-writer rw-lock)))))
            (when read-later
              (acquire-read-lock rw-lock))))))))

(defmacro with-write-lock ((rw-lock &key reading-p (wait-p t)) &body body)
  (let ((lock-var (gensym "LOCK"))
        (acquired-var (gensym "ACQUIRED"))
        (reading-p-var (gensym "READING-P"))
        (wait-p-var (gensym "WAIT-P")))
    `(let ((,lock-var ,rw-lock)
           (,acquired-var nil)
           (,reading-p-var ,reading-p)
           (,wait-p-var ,wait-p))
       (unwind-protect
            (progn
              (setf ,acquired-var (acquire-write-lock ,lock-var :reading-p ,reading-p-var :wait-p ,wait-p-var))
              (if (rw-lock-p ,acquired-var)
                  (progn ,@body)
                  (error "Unable to get rw-lock: ~A" ,lock-var)))
         (when ,acquired-var
           (release-write-lock ,lock-var :reading-p ,reading-p-var))))))

#|
(defun test-rw-locks ()
  (let ((lock (make-rw-lock)))
    (make-thread
     #'(lambda () (with-write-lock (lock)
                    (format t "1 got write lock.  Sleeping.~%")
                    (sleep 5)
                    (with-write-lock (lock)
                      (format t "1 acquired recursive lock.~%")
                      (sleep 5)
                      (with-write-lock (lock)
                        (format t "1 acquired recursive lock.~%")
                        (sleep 5)
                        (format t "1 releasing recursive write lock.~%"))
                      (format t "1 releasing recursive write lock.~%"))
                    (format t "1 releasing write lock.~%"))))
    (make-thread
     #'(lambda () (with-read-lock (lock) (format t "2 got read lock~%") (sleep 5))))
    (make-thread
     #'(lambda () (with-read-lock (lock) (format t "3 got read lock~%") (sleep 5))))
    (make-thread
     #'(lambda () (with-write-lock (lock)
                    (format t "4 got write lock.  Sleeping.~%")
                    (sleep 5)
                    (with-write-lock (lock)
                      (format t "4 acquired recursive lock.~%")
                      (sleep 5)
                      (with-write-lock (lock)
                        (format t "4 acquired recursive lock.~%")
                        (sleep 5)
                        (format t "4 releasing recursive write lock.~%"))
                      (format t "4 releasing recursive write lock.~%"))
                    (format t "4 releasing write lock.~%"))))
    (make-thread
     #'(lambda () (with-write-lock (lock)
                    (format t "5 got write lock.  Sleeping.~%")
                    (sleep 5)
                    (format t "5 releasing write lock.~%"))))
    (make-thread
     #'(lambda () (with-read-lock (lock) (format t "6 got read lock~%") (sleep 5))))
    (make-thread
     #'(lambda () (with-read-lock (lock) (format t "7 got read lock~%") (sleep 5))))))
|#
