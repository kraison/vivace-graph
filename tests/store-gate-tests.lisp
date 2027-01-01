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

;;; The tripwire: the tests' switch that catches a writer the gate
;;; missed (the plan's task 3).

(defun %sg-order-error (thunk)
  "Run THUNK.  => the GATE-ORDER-ERROR it signalled, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (graph-db::gate-order-error (c) c)))

(test tripwire-is-on-in-the-suites
  (is (eq t graph-db::*gate-tripwire*)))

(test perf-runs-with-the-tripwire-off
  ;; An entry point of the benches cannot be called here: it deletes
  ;; the run's scratch.  So: what the macro does, and who uses it.
  (let ((seen :unset) (elsewhere :unset))
    (graph-db/perf-test::with-gate-tripwire-off
      (setf seen graph-db::*gate-tripwire*)
      (bt:join-thread
       (%sg-thread (lambda ()
                     (setf elsewhere graph-db::*gate-tripwire*)))))
    (is (null seen))
    (is (null elsewhere))
    (is (eq t graph-db::*gate-tripwire*)))
  (catch 'sg-out
    (graph-db/perf-test::with-gate-tripwire-off
      (throw 'sg-out nil)))
  (is (eq t graph-db::*gate-tripwire*))
  #+sbcl
  (let ((users (mapcar #'car
                       (sb-introspect:who-macroexpands
                        'graph-db/perf-test::with-gate-tripwire-off))))
    (dolist (name '(graph-db/perf-test::run-perf
                    graph-db/perf-test::run-perf-only
                    graph-db/perf-test::run-prolog-bench
                    graph-db/perf-test::run-replication-bench))
      (is-true (member name users) "~A leaves the tripwire on" name))))

(test tripwire-order-names-the-lock
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
      (let ((tm (graph-db::transaction-manager g)))
        (graph-db::with-transaction-manager-lock (tm)
          (let ((c (%sg-order-error
                    (lambda () (graph-db::with-store-gate (g) nil)))))
            (is-true c)
            (when c
              (is (eq 'graph-db::transaction-manager
                      (graph-db::gate-order-lock c)))
              (is (eq g (graph-db::gate-order-graph c)))))
          (let ((graph-db::*gate-tripwire* nil))
            (is (eql 5 (graph-db::with-store-gate (g) 5))))))
      (bt:with-recursive-lock-held
          ((graph-db::schema-lock (graph-db::schema g)))
        (let ((c (%sg-order-error
                  (lambda () (graph-db::with-store-gate (g) nil)))))
          (is-true c)
          (when c
            (is (eq 'graph-db::schema-lock
                    (graph-db::gate-order-lock c))))))
      (bt:with-recursive-lock-held ((graph-db::views-lock g))
        (let ((c (%sg-order-error
                  (lambda () (graph-db::with-store-gate (g) nil)))))
          (is-true c)
          (when c
            (is (eq 'graph-db::views-lock
                    (graph-db::gate-order-lock c))))))
      (is (= 0 (%sg-inside (graph-db::graph-gate g)))))))

(test tripwire-order-allows-reentry
  (with-sg-graph (g)
    (let ((tm (graph-db::transaction-manager g)))
      (is (eql 6 (graph-db::with-store-gate (g)
                   (graph-db::with-transaction-manager-lock (tm)
                     (graph-db::with-store-gate (g) 6))))))))

(test tripwire-order-lists-a-peers-locks
  (with-sg-graph (g)
    (let ((names (mapcar #'car (graph-db::%gate-order-locks g))))
      (dolist (name '(graph-db::transaction-manager
                      graph-db::schema-lock graph-db::views-lock
                      graph-db::watermark-lock graph-db::txn-lock))
        (is-true (member name names) "~A is not listed" name))))
  (let ((peer (allocate-instance (find-class 'graph-db::peer-graph))))
    (dolist (name '(graph-db::lamport-lock graph-db::peer-conflicts-lock
                    graph-db::peer-rejections-lock
                    graph-db::field-stamps-lock
                    graph-db::node-origins-lock
                    graph-db::disclosures-lock))
      (is-true (slot-exists-p peer name) "no slot ~A" name)
      (is-true (member name graph-db::*gate-order-slots*)
               "~A is not listed" name))))

(defun %sg-passed-error (thunk)
  "Run THUNK.  => the GATE-PASSED-ERROR it signalled, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (graph-db::gate-passed-error (c) c)))

(test tripwire-catches-a-mapped-write
  (with-sg-graph (g)
    (with-temp-directory (other)
      (let* ((h (make-graph :sg-other (namestring other)
                            :buffer-pool-size 1000))
             (mine (graph-db::memory-mmap (graph-db::heap g)))
             (theirs (graph-db::memory-mmap (graph-db::heap h)))
             (at 4096))
        (unwind-protect
             (flet ((writes (mf)
                      ;; Each writes back what is there.
                      (let ((byte (graph-db::get-byte mf at))
                            (word (graph-db::deserialize-uint64 mf at))
                            (four (graph-db::get-bytes mf at 4)))
                        (list
                         (lambda () (graph-db::set-byte mf at byte))
                         (lambda () (graph-db::set-word mf at word))
                         (lambda () (graph-db::set-bytes mf four at 4))
                         (lambda ()
                           (graph-db::serialize-uint64 mf word at))))))
               (let ((graph-db::*tripwire-roots*
                       (list (graph-db::%store-root
                              (graph-db::location g)))))
                 (dolist (write (writes mine))
                   (let ((c (%sg-passed-error write)))
                     (is-true c)
                     (when c
                       (is-true (search "heap.dat"
                                        (graph-db::gate-passed-path c))))))
                 (dolist (write (writes theirs))
                   (is-false (%sg-passed-error write)))
                 ;; A file that grows is written too.
                 (is-true (%sg-passed-error
                           (lambda ()
                             (graph-db::extend-mapped-file mine 4096))))
                 (is-true (%sg-passed-error
                           (lambda ()
                             (graph-db::set-byte
                              (graph-db::heap g) 8192
                              (graph-db::get-byte (graph-db::heap g)
                                                  8192))))))
               ;; With no root listed, nothing signals.
               (dolist (write (writes mine))
                 (is-false (%sg-passed-error write))))
          (ignore-errors (close-graph h :snapshot-p nil)))))))

(test tripwire-leaves-the-log-alone
  (let* ((root "/a store/g/")
         (graph-db::*tripwire-roots* (list root)))
    (flet ((passed-p (name)
             (and (%sg-passed-error
                   (lambda ()
                     (graph-db::%tripwire-check
                      (concatenate 'string root name))))
                  t)))
      (dolist (name '("tx/log-0000000000000001.vgl" "txn-log/a.log"
                      ".dirty" "checkpoints/00000000000000ff/heap.dat"
                      "transaction-id.dat" "policy.dat"
                      "schema.dat.tmp" "vertex/table.dat.tmp"))
        (is-false (passed-p name) "~A signalled" name))
      (dolist (name '("heap.dat" "vertex/table.dat" "schema.dat"
                      "/heap.dat" "txn.dat" "vertex/tx"))
        (is-true (passed-p name) "~A did not signal" name))
      ;; A pathname, a root without its slash, a path elsewhere.
      (is-true (%sg-passed-error
                (lambda ()
                  (graph-db::%tripwire-check #p"/a store/g/heap.dat"))))
      (let ((graph-db::*tripwire-roots* (list "/a store/g")))
        (is-true (passed-p "heap.dat")))
      (is-false (%sg-passed-error
                 (lambda ()
                   (graph-db::%tripwire-check "/a store/g2/heap.dat"))))
      (is-false (%sg-passed-error
                 (lambda ()
                   (graph-db::%tripwire-check "/a store/heap.dat")))))))

(defun %sg-poke (file at)
  "Flip one bit of the octet at AT of FILE."
  (with-open-file (io file :direction :io :if-exists :overwrite
                           :element-type '(unsigned-byte 8))
    (file-position io at)
    (let ((byte (read-byte io)))
      (file-position io at)
      (write-byte (logxor byte 1) io))))

(test fingerprint-sees-a-change
  (with-temp-directory (dir)
    (let ((root (namestring dir)) (g nil))
      (setf g (make-graph *sg-graph-name* root :buffer-pool-size 1000))
      (let ((*graph* g))
        (with-transaction () (make-sg-thing :label "kept")))
      (close-graph g :snapshot-p nil)
      (let ((before (graph-db::%held-fingerprint root)))
        (is-true (find "heap.dat" before :key #'first :test #'string=))
        (is-true (find "vertex/table.dat" before :key #'first
                                                 :test #'string=))
        (is-false (find-if (lambda (name) (search "tx/" name))
                           before :key #'first))
        (is (equal before (graph-db::%held-fingerprint root)))
        ;; One octet of heap.dat.
        (%sg-poke (merge-pathnames "heap.dat" dir) 4096)
        (let ((poked (graph-db::%held-fingerprint root)))
          (is-false (equal before poked))
          (is (equal (remove "heap.dat" before :key #'first
                                               :test #'string=)
                     (remove "heap.dat" poked :key #'first
                                              :test #'string=)))
          (is (equal (graph-db::%held-fingerprint
                      root :except '("heap.dat"))
                     (remove "heap.dat" before :key #'first
                                               :test #'string=))))
        (%sg-poke (merge-pathnames "heap.dat" dir) 4096)
        (is (equal before (graph-db::%held-fingerprint root)))
        ;; A file is added.
        (with-open-file (out (merge-pathnames "added.dat" dir)
                             :direction :output
                             :element-type '(unsigned-byte 8))
          (write-byte 7 out))
        (is-false (equal before (graph-db::%held-fingerprint root)))
        (is (equal before
                   (graph-db::%held-fingerprint
                    root :except (lambda (name)
                                   (string= name "added.dat")))))
        (delete-file (merge-pathnames "added.dat" dir))
        (is (equal before (graph-db::%held-fingerprint root)))
        ;; A file grows by a hole and a zero.
        (with-open-file (io (merge-pathnames "schema.dat" dir)
                            :direction :io :if-exists :overwrite
                            :element-type '(unsigned-byte 8))
          (file-position io (+ (file-length io) 65535))
          (write-byte 0 io))
        (is-false (equal before (graph-db::%held-fingerprint root)))))))
