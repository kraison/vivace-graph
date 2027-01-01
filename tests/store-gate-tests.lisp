;;;; tests/store-gate-tests.lisp -- the gate that every writer of a
;;;; store's held files passes and that a checkpoint closes (GH #10119;
;;;; docs/superpowers/specs/2026-12-31-checkpoints-design.md, sections 5
;;;; and 16; the plan is docs/superpowers/plans/
;;;; 2026-12-31-checkpoints-2-gate-and-checkpoint.md).
;;;;
;;;; Every wait of a test has a limit of ten seconds: a gate that is
;;;; wrong hangs, and a hung suite reports nothing.

(in-package #:graph-db/test)

(def-suite store-gate-suite
  :description "Who waits at a store's gate, and who does not."
  :in graph-db-suite)

(in-suite store-gate-suite)

(defparameter *sg-graph-name* :sg-graph)

(def-vertex sg-thing ()
  ((label :type string))
  :sg-graph)

(defmacro with-sg-graph ((g &key memory) &body body)
  "A fresh store named *SG-GRAPH-NAME*, on disk or in memory."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,g (if ,memory
                     (graph-db::make-memory-graph *sg-graph-name*
                                                  (namestring ,dir))
                     (make-graph *sg-graph-name* (namestring ,dir)
                                 :buffer-pool-size 1000))))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors
            (graph-db::open-store-gate (graph-db::graph-gate ,g)))
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defun %sg-eventually (thunk &optional (seconds 10))
  "Call THUNK until it answers true or SECONDS have passed.  => its
value, or NIL."
  (loop with end = (+ (get-internal-real-time)
                      (* seconds internal-time-units-per-second))
        for value = (funcall thunk)
        when value return value
        when (> (get-internal-real-time) end) return nil
        do (sleep 0.005)))

(defun %sg-thread (function)
  (bt:make-thread function :name "store gate test"))

(defun %sg-ended-p (thread &optional (seconds 10))
  "True when THREAD ends within SECONDS; one that does not is destroyed."
  (or (%sg-eventually (lambda () (not (bt:thread-alive-p thread)))
                      seconds)
      (progn (ignore-errors (bt:destroy-thread thread)) nil)))

(defun %sg-inside (gate)
  (graph-db::store-gate-inside gate))

(test gate-lets-writers-through-when-open
  (let* ((gate (graph-db::make-store-gate))
         (threads
           (loop repeat 8
                 collect (%sg-thread
                          (lambda ()
                            (dotimes (i 1000)
                              (graph-db::%call-with-gate
                               (lambda () nil) gate)))))))
    (is-true (every #'%sg-ended-p threads))
    (is (= 0 (%sg-inside gate)))
    (is (= 8000 (graph-db::store-gate-passes gate)))
    (is-false (graph-db::store-gate-closed-p gate))))

(test gate-closed-holds-writers
  (let ((gate (graph-db::make-store-gate)) (past nil))
    (graph-db::close-store-gate gate)
    (is-true (graph-db::store-gate-closed-p gate))
    (let ((writer (%sg-thread
                   (lambda ()
                     (graph-db::%call-with-gate
                      (lambda () (setf past t)) gate)))))
      (sleep 0.2)
      (is-false past)
      (is (= 0 (%sg-inside gate)))
      (graph-db::open-store-gate gate)
      (is-true (%sg-ended-p writer))
      (is-true past)
      (is (= 0 (%sg-inside gate))))))

(test gate-close-waits-for-writers-past-it
  (let* ((gate (graph-db::make-store-gate))
         (in (bt:make-semaphore)) (go-on (bt:make-semaphore))
         (closed nil)
         (writer (%sg-thread
                  (lambda ()
                    (graph-db::%call-with-gate
                     (lambda ()
                       (bt:signal-semaphore in)
                       (bt:wait-on-semaphore go-on :timeout 10))
                     gate)))))
    (is-true (bt:wait-on-semaphore in :timeout 10))
    (let ((closer (%sg-thread
                   (lambda ()
                     (graph-db::close-store-gate gate)
                     (setf closed t)
                     (graph-db::open-store-gate gate)))))
      (sleep 0.2)
      (is-false closed)
      (is-true (graph-db::store-gate-closed-p gate))
      (bt:signal-semaphore go-on)
      (is-true (%sg-ended-p closer))
      (is-true closed)
      (is-true (%sg-ended-p writer))
      (is-false (graph-db::store-gate-closed-p gate)))))

(test gate-reentry-is-free
  (let* ((gate (graph-db::make-store-gate))
         (in (bt:make-semaphore)) (go-on (bt:make-semaphore))
         (again nil)
         (writer (%sg-thread
                  (lambda ()
                    (graph-db::%call-with-gate
                     (lambda ()
                       (bt:signal-semaphore in)
                       (bt:wait-on-semaphore go-on :timeout 10)
                       ;; A closer is waiting by now.
                       (graph-db::%call-with-gate
                        (lambda () (setf again t)) gate))
                     gate)))))
    (is-true (bt:wait-on-semaphore in :timeout 10))
    (let ((closer (%sg-thread
                   (lambda ()
                     (graph-db::close-store-gate gate)
                     (graph-db::open-store-gate gate)))))
      (is-true (%sg-eventually
                (lambda () (graph-db::store-gate-closed-p gate))))
      (bt:signal-semaphore go-on)
      (is-true (%sg-ended-p writer))
      (is-true again)
      (is-true (%sg-ended-p closer))
      (is (= 0 (%sg-inside gate)))
      ;; One pass: the second entry came from inside.
      (is (= 1 (graph-db::store-gate-passes gate))))))

(test gate-counts-its-passes
  (let ((gate (graph-db::make-store-gate)))
    (graph-db::%call-with-gate (lambda () nil) gate)
    (is (= 1 (graph-db::store-gate-passes gate)))
    (graph-db::%call-with-gate
     (lambda ()
       (graph-db::%call-with-gate (lambda () nil) gate))
     gate)
    (is (= 2 (graph-db::store-gate-passes gate)))))

(test gate-count-survives-an-interrupt
  ;; A writer that waits at the gate, then one that is past it, each
  ;; ended from outside by a non-local exit.
  (let ((gate (graph-db::make-store-gate)))
    (graph-db::close-store-gate gate)
    (let ((waiter (%sg-thread
                   (lambda ()
                     (catch 'sg-out
                       (graph-db::%call-with-gate
                        (lambda () nil) gate))))))
      (sleep 0.2)
      (bt:interrupt-thread waiter (lambda () (throw 'sg-out nil)))
      (is-true (%sg-ended-p waiter))
      (is (= 0 (%sg-inside gate)))
      (graph-db::open-store-gate gate)
      (is (= 0 (%sg-inside gate))))
    (let* ((in (bt:make-semaphore))
           (writer (%sg-thread
                    (lambda ()
                      (catch 'sg-out
                        (graph-db::%call-with-gate
                         (lambda ()
                           (bt:signal-semaphore in)
                           (sleep 10))
                         gate))))))
      (is-true (bt:wait-on-semaphore in :timeout 10))
      (is (= 1 (%sg-inside gate)))
      (bt:interrupt-thread writer (lambda () (throw 'sg-out nil)))
      (is-true (%sg-ended-p writer))
      (is (= 0 (%sg-inside gate))))
    ;; A new close returns at once.
    (let ((closer (%sg-thread
                   (lambda ()
                     (graph-db::close-store-gate gate)
                     (graph-db::open-store-gate gate)))))
      (is-true (%sg-ended-p closer 2)))))

(test gate-close-that-is-cut-opens-again
  ;; A closer waiting for the writers past the gate is ended: the gate
  ;; is open, and a writer started after goes through.
  (let* ((gate (graph-db::make-store-gate))
         (in (bt:make-semaphore)) (go-on (bt:make-semaphore))
         (writer (%sg-thread
                  (lambda ()
                    (graph-db::%call-with-gate
                     (lambda ()
                       (bt:signal-semaphore in)
                       (bt:wait-on-semaphore go-on :timeout 10))
                     gate)))))
    (is-true (bt:wait-on-semaphore in :timeout 10))
    (let ((closer (%sg-thread
                   (lambda ()
                     (catch 'sg-out
                       (graph-db::close-store-gate gate))))))
      (is-true (%sg-eventually
                (lambda () (graph-db::store-gate-closed-p gate))))
      (bt:interrupt-thread closer (lambda () (throw 'sg-out nil)))
      (is-true (%sg-ended-p closer))
      (is-false (graph-db::store-gate-closed-p gate))
      (let ((second (%sg-thread
                     (lambda ()
                       (graph-db::%call-with-gate (lambda () nil)
                                                  gate)))))
        (is-true (%sg-ended-p second 2)))
      (bt:signal-semaphore go-on)
      (is-true (%sg-ended-p writer)))))

(test gate-closers-take-turns
  (let ((gate (graph-db::make-store-gate)) (second nil))
    (graph-db::close-store-gate gate)
    (let ((closer (%sg-thread
                   (lambda ()
                     (graph-db::close-store-gate gate)
                     (setf second t)
                     (graph-db::open-store-gate gate)))))
      (sleep 0.2)
      (is-false second)
      (graph-db::open-store-gate gate)
      (is-true (%sg-ended-p closer))
      (is-true second)
      (is-false (graph-db::store-gate-closed-p gate)))))

(test gate-close-from-inside-signals
  (let ((gate (graph-db::make-store-gate)))
    (graph-db::%call-with-gate
     (lambda ()
       (signals graph-db:checkpoint-inside-write-error
         (graph-db::close-store-gate gate)))
     gate)
    (is-false (graph-db::store-gate-closed-p gate))
    (is (= 0 (%sg-inside gate)))))

(test gate-closer-may-not-write
  (let ((gate (graph-db::make-store-gate)))
    (graph-db::close-store-gate gate)
    (unwind-protect
         (signals error
           (graph-db::%call-with-gate (lambda () nil) gate))
      (graph-db::open-store-gate gate))
    (is (= 0 (%sg-inside gate)))))

(test gate-closed-for-a-body-opens-on-every-way-out
  (let ((gate (graph-db::make-store-gate)))
    (is (eql 7 (graph-db::with-store-gate-closed (gate)
                 (is-true (graph-db::store-gate-closed-p gate))
                 7)))
    (is-false (graph-db::store-gate-closed-p gate))
    (catch 'sg-out
      (graph-db::with-store-gate-closed (gate)
        (throw 'sg-out nil)))
    (is-false (graph-db::store-gate-closed-p gate))))

(test gate-without-a-graph-is-none
  (is (eql 1 (graph-db::with-store-gate (nil) 1)))
  (let ((bare (allocate-instance (find-class 'graph-db::graph))))
    (is (null (graph-db::graph-gate bare)))
    (is (eql 2 (graph-db::with-store-gate (bare) 2)))))

(test a-store-has-a-gate
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
      (let ((gate (graph-db::graph-gate g)))
        (is-true (graph-db::store-gate-p gate))
        (is-true (slot-boundp g 'graph-db::checkpoint-lock))
        (is (eql 3 (graph-db::with-store-gate (g)
                     (is (= 1 (%sg-inside gate)))
                     3)))
        (is (= 0 (%sg-inside gate)))))))
