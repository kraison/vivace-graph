;;;; tests/mailbox-tests.lisp -- one thread sends, another waits
;;;; (mailbox.lisp).  On CCL the receiver held the lock a sender needs
;;;; for as long as it waited (GH #557).

(in-package #:graph-db/test)

(def-suite mailbox-suite
  :description "Messages between threads."
  :in graph-db-suite)

(in-suite mailbox-suite)

(defun %mb-seconds (fun)
  "How long FUN takes, and what it returns."
  (let* ((start (get-internal-real-time))
         (value (funcall fun)))
    (values (/ (- (get-internal-real-time) start)
               internal-time-units-per-second)
            value)))

(defun %mb-drain (mailbox n)
  "A thread that receives N messages, waiting a second at a time as the
engine's loops do.  => them, when joined."
  (bordeaux-threads:make-thread
   (lambda ()
     (loop with messages = '()
           until (= n (length messages))
           do (let ((message (graph-db::receive-message mailbox
                                                        :timeout 1)))
                (when message (push message messages)))
           finally (return (nreverse messages))))))

(test a-send-does-not-wait-for-a-receiver-that-waits
  (let* ((mailbox (graph-db::make-mailbox))
         (receiver (%mb-drain mailbox 5))
         (times (loop for i from 1 to 5
                      do (sleep 1/5)
                      collect (%mb-seconds
                               (lambda ()
                                 (graph-db::send-message mailbox i))))))
    (is (every (lambda (s) (< s 1/4)) times) "~S" (mapcar #'float times))
    (is (equal '(1 2 3 4 5) (bordeaux-threads:join-thread receiver)))))

(test a-waiting-receiver-gets-a-message-when-it-is-sent
  "Not when its wait is over."
  (let* ((mailbox (graph-db::make-mailbox))
         (sender (bordeaux-threads:make-thread
                  (lambda ()
                    (sleep 1/2)
                    (graph-db::send-message mailbox :hello)))))
    (multiple-value-bind (seconds message)
        (%mb-seconds (lambda ()
                       (graph-db::receive-message mailbox :timeout 8)))
      (is (eq :hello message))
      (is (< seconds 4) "~F s" seconds))
    (bordeaux-threads:join-thread sender)))

(test a-receiver-waits-as-long-as-it-was-told
  "And does next to nothing meanwhile."
  (let ((mailbox (graph-db::make-mailbox))
        (cpu (get-internal-run-time)))
    (multiple-value-bind (seconds message)
        (%mb-seconds (lambda ()
                       (graph-db::receive-message mailbox :timeout 1)))
      (is (null message))
      (is (<= 9/10 seconds 4) "~F s" seconds)
      (is (< (/ (- (get-internal-run-time) cpu)
                internal-time-units-per-second)
             (* 6/10 seconds))))))

(test every-message-arrives-once-and-in-its-senders-order
  (let* ((mailbox (graph-db::make-mailbox))
         (receiver (%mb-drain mailbox 1000))
         (senders (loop for s below 4
                        collect (let ((s s))
                                  (bordeaux-threads:make-thread
                                   (lambda ()
                                     (dotimes (i 250)
                                       (graph-db::send-message
                                        mailbox (cons s i)))))))))
    (mapc #'bordeaux-threads:join-thread senders)
    (let ((messages (bordeaux-threads:join-thread receiver)))
      (dotimes (s 4)
        (is (equal (loop for i below 250 collect i)
                   (loop for (from . i) in messages
                         when (= from s) collect i)))))))

(test a-commit-does-not-wait-for-a-slave-that-has-nothing-to-read
  "A commit hands nothing to the thread that serves a slave: that
thread sends from the commit log (GH #10078).  Until then a commit put
the transaction in its mailbox, with the manager's lock held."
  (%sv-with-master (g)
    (%sv-with-socket-pair (client server)
      (graph-db::write-plist-packet
       (list :replication-key "k" :highest-transaction-id 0) client)
      (let ((session (bordeaux-threads:make-thread
                      (graph-db::make-slave-session-handler g server))))
        (is-true (%sv-wait (lambda () (graph-db::slaves g))))
        (let ((times (loop for key in '("a" "b" "c")
                           do (sleep 1/5)
                           collect (%mb-seconds
                                    (lambda () (%sv-commit key))))))
          (is (every (lambda (s) (< s 9/10)) times)
              "~S" (mapcar #'float times)))
        (graph-db::broadcast-to-slaves :shutdown g)
        (bordeaux-threads:join-thread session)))))
