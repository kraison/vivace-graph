(in-package :graph-db)

(defstruct (mailbox
             (:conc-name mb-)
             (:constructor %make-mailbox))
  (lock (make-lock))
  (queue (make-queue))
  ;; Counts the messages in QUEUE, so that a receiver waits without LOCK,
  ;; which a sender needs (GH #557).
  #+ccl (arrived (ccl:make-semaphore)))

(defun make-mailbox ()
  #+sbcl (sb-concurrency:make-mailbox)
  #+lispworks (mp:make-mailbox)
  ;; CCL and ECL have no native mailbox: a lock and a queue.  The
  ;; peer-replication device single-writer funnel needs a working mailbox
  ;; on ECL (the ship target).
  #+(or ccl ecl) (%make-mailbox))

(defun send-message (mailbox message)
  #+sbcl (sb-concurrency:send-message mailbox message)
  #+lispworks(mp:mailbox-send mailbox message)
  #+(or ccl ecl) (with-lock ((mb-lock mailbox))
                   (enqueue (mb-queue mailbox) message))
  #+ccl (ccl:signal-semaphore (mb-arrived mailbox)))

(defun receive-message (mailbox &key (timeout 1))
  "The next message in MAILBOX, or NIL when none comes in TIMEOUT
seconds.  A message is never NIL."
  #+sbcl (sb-concurrency:receive-message mailbox :timeout timeout)
  #+lispworks (mp:mailbox-read mailbox nil timeout)
  #+ccl (when (ccl:timed-wait-on-semaphore (mb-arrived mailbox) timeout)
          (with-lock ((mb-lock mailbox))
            (dequeue (mb-queue mailbox))))
  ;; ECL: poll the queue under the lock until a message arrives or TIMEOUT
  ;; elapses.
  #+ecl (let ((deadline (+ (get-internal-real-time)
                           (max 1 (round (* timeout internal-time-units-per-second))))))
          (loop
            (let ((msg (with-lock ((mb-lock mailbox))
                         (dequeue (mb-queue mailbox)))))
              (when msg (return msg)))
            (when (>= (get-internal-real-time) deadline) (return nil))
            (sleep 0.005))))
