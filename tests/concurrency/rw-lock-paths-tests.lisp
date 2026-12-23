;;;; The rw-lock's paths no test took (GH #604): printing, a release by
;;;; a thread that does not hold the lock, and the unwinds of a queued
;;;; writer: one at the front with another queued behind it, and an
;;;; upgrade from a read lock.  The custom lock only: CCL uses its
;;;; native lock.

(in-package #:graph-db/concurrency-test)

(in-suite rw-lock-suite)

(defun %rp-wait-until (fn &key (seconds 2))
  "Call FN until it returns true or SECONDS pass; its last value."
  (loop with end = (+ (get-internal-real-time)
                      (* seconds internal-time-units-per-second))
        for value = (funcall fn)
        when (or value (> (get-internal-real-time) end))
          return value
        do (sleep 0.005)))

(defun %rp-thread (fn)
  "A thread running FN.  An error ends it with (:ERROR text), failing
its test: unhandled, it would end a --non-interactive run."
  (bt:make-thread
   (lambda ()
     (handler-case (funcall fn)
       (error (c) (list :error (princ-to-string c)))))))

#+(or sbcl lispworks ecl)
(defun %rp-queued (lock)
  "How many writers hold or wait for LOCK."
  (graph-db::queue-length (graph-db::lock-writer-queue lock)))

(defmacro %rp-error-text (form)
  "The text of the error FORM signals, or NIL."
  `(handler-case (progn ,form nil)
     (error (c) (princ-to-string c))))

#+(or sbcl lispworks ecl)
(test printing-a-rw-lock-shows-its-writer-and-readers
  "PRINT-RW-LOCK names the writer and counts the readers."
  (let ((lock (make-rw-lock)))
    (is (search "W: NIL, R: 0" (princ-to-string lock)))
    (acquire-read-lock lock)
    (unwind-protect (is (search "W: NIL, R: 1" (princ-to-string lock)))
      (release-read-lock lock))
    (acquire-write-lock lock)
    (unwind-protect
         (is (search (format nil "W: ~A, R: 0" (bt:current-thread))
                     (princ-to-string lock)))
      (release-write-lock lock))))

#+(or sbcl lispworks ecl)
(test releasing-a-write-lock-it-does-not-hold-is-refused
  "RELEASE-WRITE-LOCK by a thread that does not hold the write lock
signals, on a free lock and on another thread's, and leaves the
holder's lock as it was."
  (let ((lock (make-rw-lock))
        (held (bt:make-semaphore))
        (release (bt:make-semaphore))
        (holder nil))
    (is (search "don't own" (%rp-error-text (release-write-lock lock))))
    (is (null (lock-writer lock)))
    (setf holder (%rp-thread
                  (lambda ()
                    (with-write-lock (lock)
                      (bt:signal-semaphore held)
                      (bt:wait-on-semaphore release)))))
    (bt:wait-on-semaphore held)
    (unwind-protect
         (progn
           (is (search "don't own"
                       (%rp-error-text (release-write-lock lock))))
           (is (eq holder (lock-writer lock)))
           (is (= 1 (%rp-queued lock))))
      (bt:signal-semaphore release)
      (%join-thread-with-timeout holder))
    (is (null (lock-writer lock)))
    (is (zerop (%rp-queued lock)))))

#+(or sbcl lispworks ecl)
(test an-aborted-front-writer-hands-the-lock-to-the-next-one
  "A writer aborted while it waits for a reader to drain, with another
writer queued behind it, wakes that writer: it takes the lock once the
reader leaves (GH #575's twin, with a writer queued)."
  (let ((lock (make-rw-lock))
        (have-read (bt:make-semaphore))
        (leave (bt:make-semaphore))
        (reader nil)
        (w1 nil)
        (w2 nil))
    (setf reader (%rp-thread
                  (lambda ()
                    (with-read-lock (lock)
                      (bt:signal-semaphore have-read)
                      (bt:wait-on-semaphore leave)))))
    (bt:wait-on-semaphore have-read)
    (setf w1 (%rp-thread (lambda () (acquire-write-lock lock))))
    (is-true (%rp-wait-until (lambda () (lock-writer lock))))
    (setf w2 (%rp-thread
              (lambda () (with-write-lock (lock) :second))))
    (is-true (%rp-wait-until (lambda () (= 2 (%rp-queued lock)))))
    (sleep 0.05)                        ; W2 parks on its waker
    (bt:destroy-thread w1)
    (is-true (%rp-wait-until (lambda () (= 1 (%rp-queued lock)))))
    (bt:signal-semaphore leave)
    (%join-thread-with-timeout reader)
    (is (eq :second (ignore-errors (%join-thread-with-timeout w2))))
    (is (null (lock-writer lock)))
    (is (zerop (lock-readers lock)))))

#+(or sbcl lispworks ecl)
(test an-aborted-upgrade-gets-its-read-lock-back
  "An upgrade aborted while it waits behind a writer that still waits
for another reader gets its read lock back: its WITH-READ-LOCK leaves
cleanly, and the writer takes the lock only when both have left."
  (let ((lock (make-rw-lock))
        (have-read (bt:make-semaphore))
        (upgrade (bt:make-semaphore))
        (leave (bt:make-semaphore))
        (failures '())
        (wrote nil)
        (other nil)
        (upgrader nil)
        (writer nil))
    (flet ((noting-failures (fn)
             (lambda ()
               (handler-case (funcall fn)
                 (error (c) (push (princ-to-string c) failures))))))
      (setf other (%rp-thread
                   (noting-failures
                    (lambda ()
                      (with-read-lock (lock)
                        (bt:signal-semaphore have-read)
                        (bt:wait-on-semaphore leave))))))
      (setf upgrader (%rp-thread
                      (noting-failures
                       (lambda ()
                         (with-read-lock (lock)
                           (bt:signal-semaphore have-read)
                           (bt:wait-on-semaphore upgrade)
                           (catch 'abort-upgrade
                             (with-write-lock (lock :reading-p t)
                               :upgraded)))))))
      (bt:wait-on-semaphore have-read)
      (bt:wait-on-semaphore have-read)
      (setf writer (%rp-thread
                    (noting-failures
                     (lambda () (with-write-lock (lock) (setf wrote t))))))
      (is-true (%rp-wait-until (lambda () (lock-writer lock))))
      (bt:signal-semaphore upgrade)
      (is-true (%rp-wait-until (lambda () (= 2 (%rp-queued lock)))))
      (sleep 0.05)                      ; the upgrade parks
      (bt:interrupt-thread upgrader
                           (lambda () (throw 'abort-upgrade nil)))
      (%join-thread-with-timeout upgrader)
      (sleep 0.05)
      (is-false wrote "the writer wrote while a reader held the lock")
      (is (= 1 (lock-readers lock)))
      (bt:signal-semaphore leave)
      (%join-thread-with-timeout other)
      (%join-thread-with-timeout writer)
      (is-true wrote)
      (is (null failures) "~{~A~^; ~}" failures)
      (is (null (lock-writer lock)))
      (is (zerop (lock-readers lock))))))

#+(or sbcl lispworks ecl)
(defun %rp-drain-signals (lock)
  "The count on LOCK's drain semaphore."
  (#+sbcl sb-thread:semaphore-count
   #+(or lispworks ecl) mp:semaphore-count
   (graph-db::lock-semaphore lock)))

#+(or sbcl lispworks ecl)
(test a-drain-signal-left-on-an-idle-lock-does-not-refuse-the-try
  "A writer unwound while it waits for a reader to drain, after that
reader's signal, leaves the signal on the lock.  A try with :wait-p nil
still takes the idle lock (GH #615)."
  (let* ((lock (make-rw-lock))
         (base (%rp-drain-signals lock))
         (have-read (bt:make-semaphore))
         (leave (bt:make-semaphore))
         (inside (bt:make-semaphore))
         (proceed (bt:make-semaphore))
         (reader (%rp-thread
                  (lambda ()
                    (with-read-lock (lock)
                      (bt:signal-semaphore have-read)
                      (bt:wait-on-semaphore leave)))))
         (writer nil))
    (bt:wait-on-semaphore have-read)
    (setf writer (%rp-thread
                  (lambda () (catch 'unwind (acquire-write-lock lock)))))
    (is-true (%rp-wait-until (lambda () (lock-writer lock))))
    (sleep 0.05)                        ; it waits for the reader
    (bt:interrupt-thread writer
                         (lambda ()
                           (bt:signal-semaphore inside)
                           (bt:wait-on-semaphore proceed)
                           (throw 'unwind nil)))
    (bt:wait-on-semaphore inside)
    (bt:signal-semaphore leave)         ; its signal finds no one waiting
    (%join-thread-with-timeout reader)
    (bt:signal-semaphore proceed)
    (%join-thread-with-timeout writer)
    (is (= (1+ base) (%rp-drain-signals lock)))
    (is (null (lock-writer lock)))
    (is (zerop (lock-readers lock)))
    (is (zerop (%rp-queued lock)))
    (let ((got (acquire-write-lock lock :wait-p nil)))
      (is (rw-lock-p got))
      (when got (release-write-lock lock)))))

#+(or sbcl lispworks ecl)
(test the-only-reader-upgrades-without-waiting
  "A try-upgrade, :wait-p nil :reading-p t, takes the lock from its
only reader and gives the read lock back on release, by the function
and by WITH-WRITE-LOCK, leaving no drain signal (GH #616)."
  (let* ((lock (make-rw-lock))
         (base (%rp-drain-signals lock)))
    (acquire-read-lock lock)
    (let ((got (acquire-write-lock lock :wait-p nil :reading-p t)))
      (is (rw-lock-p got))
      (is (eq (bt:current-thread) (lock-writer lock)))
      (is (zerop (lock-readers lock)))
      (when got (release-write-lock lock :reading-p t)))
    (is (= 1 (lock-readers lock)))
    (is (null (lock-writer lock)))
    (is (eq :upgraded
            (ignore-errors
             (with-write-lock (lock :reading-p t :wait-p nil) :upgraded))))
    (is (= 1 (lock-readers lock)))
    (release-read-lock lock)
    (is (zerop (lock-readers lock)))
    (is (= base (%rp-drain-signals lock)))))

#+(or sbcl lispworks ecl)
(test a-try-upgrade-is-refused-beside-another-reader
  "A try-upgrade is refused while another reader holds the lock, and
one passing :reading-p t with no read lock is refused too, the reader
count never driven below zero (GH #616)."
  (let ((lock (make-rw-lock))
        (have-read (bt:make-semaphore))
        (leave (bt:make-semaphore))
        (other nil))
    (setf other (%rp-thread
                 (lambda ()
                   (with-read-lock (lock)
                     (bt:signal-semaphore have-read)
                     (bt:wait-on-semaphore leave)))))
    (bt:wait-on-semaphore have-read)
    (acquire-read-lock lock)
    (unwind-protect
         (progn
           (is (null (acquire-write-lock lock :wait-p nil :reading-p t)))
           (is (= 2 (lock-readers lock)))
           (is (null (lock-writer lock)))
           (is (zerop (%rp-queued lock))))
      (release-read-lock lock)
      (bt:signal-semaphore leave)
      (%join-thread-with-timeout other))
    (is (zerop (lock-readers lock))))
  (let* ((lock (make-rw-lock))
         (got (acquire-write-lock lock :wait-p nil :reading-p t)))
    (is (null got))
    (is (zerop (lock-readers lock)))
    (is (null (lock-writer lock)))
    (when got (release-write-lock lock))))

#+(or sbcl lispworks ecl)
(test an-aborted-upgrade-waits-out-a-writer-that-writes
  "An upgrade aborted while it waits behind a writer that is writing
gets its read lock back only when that writer releases: a reader and a
writer never hold the lock at once (GH #617)."
  (let ((lock (make-rw-lock))
        (have-read (bt:make-semaphore))
        (upgrade (bt:make-semaphore))
        (w-in (bt:make-semaphore))
        (w-out (bt:make-semaphore))
        (seen :not-yet)
        (upgrader nil)
        (writer nil))
    (setf upgrader (%rp-thread
                    (lambda ()
                      (with-read-lock (lock)
                        (bt:signal-semaphore have-read)
                        (bt:wait-on-semaphore upgrade)
                        (catch 'abort-upgrade
                          (with-write-lock (lock :reading-p t) :upgraded))
                        (setf seen (list (lock-writer lock)
                                         (lock-readers lock)))))))
    (bt:wait-on-semaphore have-read)
    (setf writer (%rp-thread
                  (lambda ()
                    (with-write-lock (lock)
                      (bt:signal-semaphore w-in)
                      (bt:wait-on-semaphore w-out)))))
    (is-true (%rp-wait-until (lambda () (lock-writer lock))))
    (bt:signal-semaphore upgrade)       ; the writer stops waiting
    (bt:wait-on-semaphore w-in)
    (is-true (%rp-wait-until (lambda () (= 2 (%rp-queued lock)))))
    (sleep 0.05)                        ; the upgrade parks
    (bt:interrupt-thread upgrader
                         (lambda () (throw 'abort-upgrade nil)))
    (sleep 0.2)
    (is (eq :not-yet seen) "a reader while the writer wrote: ~S" seen)
    (is (zerop (lock-readers lock)))
    (bt:signal-semaphore w-out)
    (%join-thread-with-timeout writer)
    (%join-thread-with-timeout upgrader)
    (is (equal '(nil 1) seen))
    (is (null (lock-writer lock)))
    (is (zerop (lock-readers lock)))))

;;; ---------------------------------------------------------------------------
;;; Waking the readers (GH #664)
;;; ---------------------------------------------------------------------------

#+(or sbcl lispworks graph-db-ecl-modern-mp)
(defmacro %rp-counting-wakes ((count lock &key (before nil)) &body body)
  "Run BODY with COUNT the number of times LOCK's readers were called to
wake.  The form BEFORE runs ahead of each call, which it may prevent by a
non-local exit."
  (let ((original (gensym "ORIGINAL")) (the-lock (gensym "LOCK")))
    `(let ((,original (fdefinition 'graph-db::%broadcast-readers))
           (,the-lock ,lock)
           (,count 0))
       (unwind-protect
            (progn
              (setf (fdefinition 'graph-db::%broadcast-readers)
                    (lambda (rw-lock)
                      (when (eq rw-lock ,the-lock)
                        (incf ,count)
                        ,before)
                      (funcall ,original rw-lock)))
              ,@body)
         (setf (fdefinition 'graph-db::%broadcast-readers) ,original)))))

#+(or sbcl lispworks graph-db-ecl-modern-mp)
(defun %rp-parked-readers (lock n)
  "N threads that each wait to read LOCK, whose write lock the caller
holds, and then answer :READ; parked by the time this returns."
  (let* ((started (bt:make-semaphore))
         (threads (loop repeat n
                        collect (%rp-thread
                                 (lambda ()
                                   (bt:signal-semaphore started)
                                   (catch 'stop-reading
                                     (with-read-lock (lock) :read)))))))
    (loop repeat n do (bt:wait-on-semaphore started))
    (sleep 0.1)                         ; each parks
    threads))

#+(or sbcl lispworks graph-db-ecl-modern-mp)
(defun %rp-answers (threads)
  "What each of THREADS answered, :STUCK for one that never ended."
  (loop for thread in threads
        collect (handler-case (%join-thread-with-timeout thread)
                  (error () :stuck))))

#+(or sbcl lispworks graph-db-ecl-modern-mp)
(test a-release-no-reader-waits-for-wakes-none
  "GH #664: a write lock let go with no reader parked makes no call to
wake one: a plain release, a nested one, a downgrade, a try, and a writer
aborted while it waited for a reader to drain."
  (let ((lock (make-rw-lock)))
    (%rp-counting-wakes (wakes lock)
      (with-write-lock (lock) (with-write-lock (lock) t))
      (is (= 0 wakes) "a release and a nested one")
      (with-write-lock (lock :wait-p nil) t)
      (is (= 0 wakes) "a try")
      (with-read-lock (lock)
        (with-write-lock (lock :reading-p t) t)
        (is (= 0 wakes) "a downgrade")
        (let ((writer (%rp-thread (lambda () (acquire-write-lock lock)))))
          (is-true (%rp-wait-until (lambda () (lock-writer lock))))
          (sleep 0.05)                  ; it waits for this reader
          (bt:destroy-thread writer)
          (is-true (%rp-wait-until
                    (lambda () (null (lock-writer lock)))))
          (is (= 0 wakes) "an aborted writer"))))))

#+(or sbcl lispworks graph-db-ecl-modern-mp)
(test one-wake-lets-in-every-parked-reader
  "GH #664: readers parked behind two writers are let in, all by one
wake, when the second writer releases; the release after that wakes none."
  (let ((lock (make-rw-lock)) (readers nil) (second nil))
    (%rp-counting-wakes (wakes lock)
      (with-write-lock (lock)
        (setf readers (%rp-parked-readers lock 3)
              second (%rp-thread
                      (lambda ()
                        (with-write-lock (lock)
                          (sleep 0.1)
                          (list wakes (lock-readers lock))))))
        (is-true (%rp-wait-until (lambda () (= 2 (%rp-queued lock)))))
        (sleep 0.05))
      (is (equal '((0 0)) (%rp-answers (list second)))
          "the first release wakes the writer alone")
      (is (equal '(:read :read :read) (%rp-answers readers)))
      (is (= 1 wakes))
      (with-write-lock (lock) t)
      (is (= 1 wakes) "no reader is parked any longer"))))

#+(or sbcl lispworks graph-db-ecl-modern-mp)
(test an-aborted-writer-lets-in-a-parked-reader
  "GH #664: a reader parked behind a writer that waits for another reader
to drain gets in when that writer is aborted, the other still reading."
  (let ((lock (make-rw-lock)))
    (with-read-lock (lock)
      (let ((writer (%rp-thread (lambda () (acquire-write-lock lock)))))
        (is-true (%rp-wait-until (lambda () (lock-writer lock))))
        (let ((readers (%rp-parked-readers lock 1)))
          (is (= 1 (lock-readers lock)))
          (bt:destroy-thread writer)
          (is (equal '(:read) (%rp-answers readers))))))))

#+(or sbcl lispworks graph-db-ecl-modern-mp)
(test an-aborted-reader-leaves-its-neighbour-to-be-woken
  "GH #664: of two parked readers one is aborted; the release still lets
the other in.  A reader aborted alone costs one spare wake at most."
  (let ((lock (make-rw-lock)) (readers nil))
    (flet ((abort-reader (thread)
             (bt:interrupt-thread thread
                                  (lambda () (throw 'stop-reading :gone)))
             (is (equal '(:gone) (%rp-answers (list thread))))))
      (%rp-counting-wakes (wakes lock)
        (with-write-lock (lock)
          (setf readers (%rp-parked-readers lock 2))
          (abort-reader (first readers)))
        (is (equal '(:read) (%rp-answers (rest readers))))
        (is (= 1 wakes))
        (with-write-lock (lock)
          (abort-reader (first (%rp-parked-readers lock 1))))
        (is (<= 1 wakes 2))
        (setf wakes 0)
        (with-write-lock (lock) t)
        (is (= 0 wakes))
        (is (zerop (lock-readers lock)))))))

#+(or sbcl lispworks graph-db-ecl-modern-mp)
(test a-wake-cut-short-is-made-by-the-next-release
  "GH #664: a writer unwound as its release was about to wake the parked
readers leaves them to the next release, which lets them in."
  (let ((lock (make-rw-lock)) (readers nil) (cut nil))
    (%rp-counting-wakes (wakes lock :before (unless cut
                                              (setf cut t)
                                              (throw 'cut :cut)))
      (is (eq :cut (catch 'cut
                     (with-write-lock (lock)
                       (setf readers (%rp-parked-readers lock 2)))
                     :released)))
      (is (null (lock-writer lock)))
      (with-write-lock (lock) t)
      (is (= 2 wakes))
      (is (equal '(:read :read) (%rp-answers readers))))))
