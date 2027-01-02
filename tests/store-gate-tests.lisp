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

(defun %sg-make (dir memory reopen)
  "A fresh store named *SG-GRAPH-NAME* in DIR.  With REOPEN it is
closed and opened: the open is what installs a declared view (GH
#10126)."
  (flet ((make ()
           (if memory
               (graph-db::make-memory-graph *sg-graph-name* dir)
               (make-graph *sg-graph-name* dir :buffer-pool-size 1000)))
         (reopen ()
           (if memory
               (graph-db::open-memory-graph *sg-graph-name* dir)
               (open-graph *sg-graph-name* dir
                           :buffer-pool-size 1000))))
    (let ((g (make)))
      (cond (reopen (close-graph g) (reopen))
            (t g)))))

(defmacro with-sg-graph ((g &key memory reopen) &body body)
  "A fresh store named *SG-GRAPH-NAME*, on disk or in memory."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,g (%sg-make (namestring ,dir) ,memory ,reopen)))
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
  "A thread that calls FUNCTION with this thread's store bindings."
  (let ((graph *graph*)
        (directory graph-db::*system-directory*)
        (registry graph-db::*type-registry*)
        (clock graph-db:*system-clock*))
    (bt:make-thread (lambda ()
                      (let ((*graph* graph)
                            (graph-db::*system-directory* directory)
                            (graph-db::*type-registry* registry)
                            (graph-db:*system-clock* clock))
                        (funcall function)))
                    :name "store gate test")))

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

(test gate-closers-do-not-starve-writers
  ;; A closer that closes again as soon as it has opened: the writers
  ;; that waited pass before it may.  Without that, four threads that
  ;; commit under a loop of checkpoints barely move (a memory hub's,
  ;; tests/memory-log-tests.lisp).
  (let* ((gate (graph-db::make-store-gate))
         (stop nil) (closes 0)
         (closer (%sg-thread
                  (lambda ()
                    (loop until stop
                          do (graph-db::close-store-gate gate)
                             (incf closes)
                             (sleep 0.002)
                             (graph-db::open-store-gate gate)))))
         (writers
           (loop repeat 4
                 collect (%sg-thread
                          (lambda ()
                            (dotimes (i 50)
                              (graph-db::%call-with-gate
                               (lambda () (sleep 0.0005)) gate)))))))
    (is-true (every (lambda (writer) (%sg-ended-p writer 10)) writers))
    (setf stop t)
    (is-true (%sg-ended-p closer))
    (is (< 3 closes))
    (is (= 0 (%sg-inside gate)))
    (is (= 0 (graph-db::store-gate-waiting gate)))
    (is (= 0 (graph-db::store-gate-owed gate)))
    (is (= 200 (graph-db::store-gate-passes gate)))))

(test gate-writer-that-gives-up-is-not-waited-for
  ;; A writer that waited and was cut is owed nothing: a close after
  ;; the open does not wait for it.
  (let ((gate (graph-db::make-store-gate)))
    (graph-db::close-store-gate gate)
    (let ((waiter (%sg-thread
                   (lambda ()
                     (catch 'sg-out
                       (graph-db::%call-with-gate
                        (lambda () nil) gate))))))
      (is-true (%sg-eventually
                (lambda () (= 1 (graph-db::store-gate-waiting gate)))))
      (bt:interrupt-thread waiter (lambda () (throw 'sg-out nil)))
      (is-true (%sg-ended-p waiter))
      (is (= 0 (graph-db::store-gate-waiting gate)))
      (graph-db::open-store-gate gate)
      (is (= 0 (graph-db::store-gate-owed gate)))
      (let ((closer (%sg-thread
                     (lambda ()
                       (graph-db::close-store-gate gate)
                       (graph-db::open-store-gate gate)))))
        (is-true (%sg-ended-p closer 2))))))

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

(test tripwire-catches-a-mapped-write-through-a-link
  ;; A mapped file is known by its truename, and a store's root may be
  ;; reached through a link: macOS's temporary folder is (run 110).
  (with-sg-graph (g)
    (with-temp-directory (dir)
      (let ((link (merge-pathnames "a-link" dir))
            (mine (graph-db::memory-mmap (graph-db::heap g))))
        (when (graph-db-test-scratch:make-symlink
               (string-right-trim
                "/" (graph-db::%store-root (graph-db::location g)))
               link)
          (let ((graph-db::*tripwire-roots*
                  (list (concatenate 'string (namestring link) "/"))))
            (is-true (%sg-passed-error
                      (lambda ()
                        (graph-db::set-byte
                         mine 4096 (graph-db::get-byte mine 4096)))))
            ;; And a file named through the link, as before.
            (is-true (%sg-passed-error
                      (lambda ()
                        (graph-db::%tripwire-check
                         (concatenate 'string (namestring link)
                                      "/schema.dat")))))))))))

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
                      "/heap.dat" "txn.dat" "vertex/tx" "x"))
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
        ;; A file that cannot be read is one that is gone.
        (when (graph-db-test-scratch:make-symlink
               "/no/such/file" (merge-pathnames "dangling" dir))
          (is (equal '("dangling" :gone nil)
                     (find "dangling" (graph-db::%held-fingerprint root)
                           :key #'first :test #'string=)))
          (delete-file (merge-pathnames "dangling" dir)))
        ;; A file grows by a hole and a zero.
        (with-open-file (io (merge-pathnames "schema.dat" dir)
                            :direction :io :if-exists :overwrite
                            :element-type '(unsigned-byte 8))
          (file-position io (+ (file-length io) 65535))
          (write-byte 0 io))
        (is-false (equal before (graph-db::%held-fingerprint root)))))))

;;; Who is held at a closed gate, and who is not (the plan's task 4:
;;; the writers that take the manager's lock).

(def-vertex sg-doc ()
  ((title :type string)
   (embedding :vector-index t))
  :sg-graph)

(def-view sg-by-label :lessp (sg-thing :sg-graph)
  (:map (lambda (thing) (yield (slot-value thing 'label) nil))))

(def-vertex sg-counted ()
  ((kind :type string))
  :sg-count-graph)

(def-count-index sg-counted (kind) :sg-count-graph :name sg-count-kind)

(defun %sg-held-p (graph thunk)
  "Close GRAPH's gate and run THUNK in a thread.  => true when the
thread came to wait at the gate, NIL when it ended without: the gate
counts who waits at it, so nothing here goes by the clock.  Then the
gate is opened and THUNK is waited for; an error of its is signalled
here."
  (let ((gate (graph-db::graph-gate graph))
        (root (graph-db::%store-root (graph-db::location graph)))
        (failure nil) (thread nil) (held nil)
        (*graph* graph))
    (graph-db::close-store-gate gate)
    ;; As while a checkpoint copies: a writer that wrote a file of the
    ;; store's and then came to the gate signals, and fails its test.
    (bt:with-lock-held (graph-db::*tripwire-roots-lock*)
      (push root graph-db::*tripwire-roots*))
    (unwind-protect
         (progn
           (setf thread (%sg-thread
                         (lambda ()
                           (handler-case (funcall thunk)
                             (error (c) (setf failure c))))))
           (unless (%sg-eventually
                    (lambda ()
                      (or (setf held
                                (plusp (graph-db::store-gate-waiting
                                        gate)))
                          (not (bt:thread-alive-p thread))))
                    60)
             (error "A writer neither ended nor came to the gate.")))
      (bt:with-lock-held (graph-db::*tripwire-roots-lock*)
        (setf graph-db::*tripwire-roots*
              (remove root graph-db::*tripwire-roots* :count 1)))
      (graph-db::open-store-gate gate))
    (unless (%sg-ended-p thread)
      (error "A writer did not end once the gate was open."))
    (when failure (error failure))
    held))

(defun %sg-labels (g)
  (sort (map-vertices (lambda (v) (slot-value v 'label)) g
                      :collect-p t :vertex-type 'sg-thing)
        #'string<))

(defun %sg-embedding (base)
  (let ((v (make-array 4 :element-type 'single-float)))
    (dotimes (i 4 v)
      (setf (aref v i) (coerce (+ base (* 0.1 i)) 'single-float)))))

(test gate-holds-a-commit
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
      (is-true (%sg-held-p g (lambda ()
                               (with-transaction ()
                                 (make-sg-thing :label "a")))))
      (is (equal '("a") (%sg-labels g)))
      (is (= 0 (%sg-inside (graph-db::graph-gate g)))))))

(test gate-holds-the-attempt-under-the-manager-lock
  ;; Past its attempts a transaction runs under the manager's lock:
  ;; it takes the gate first, so its commit does not enter it there.
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
      (is-true (%sg-held-p
                g (lambda ()
                    (let ((graph-db::*maximum-transaction-attempts* 0))
                      (with-transaction ()
                        (make-sg-thing :label "b"))))))
      (is (equal '("b") (%sg-labels g))))))

(test gate-holds-a-slave-apply
  (multiple-value-bind (handshake txs) (%sv-recording '(1))
    (with-temp-directory (dir)
      (%fd-with-slave (g stub ended-by dir)
          (handshake)
        (let ((tx (first txs)))
          (is-true (%sg-held-p
                    g (lambda ()
                        (graph-db::apply-received-record
                         g (first tx) (%fd-body tx)))))
          (is (equal (list (first tx)) (%fd-log-ids g))))))))

(test gate-holds-a-pull
  (with-pv-device (g dir)
    (let ((shipped (gen-id)) (streamed (gen-id)))
      (is-true (%sg-held-p
                g (lambda ()
                    (pv-ship g shipped (pv-data "shipped" 0.9 0.1)))))
      (is-true (lookup-vertex shipped))
      (is-true (%sg-held-p
                g (lambda ()
                    (pv-stream g (make-instance
                                  'graph-db::tx-create
                                  :node (pv-node g streamed
                                                 (pv-data "s" 0 1)))))))
      (is-true (lookup-vertex streamed))
      (is-true (%sg-held-p
                g (lambda ()
                    (graph-db::apply-peer-purge g (list shipped)))))
      (is-false (lookup-vertex shipped)))))

(test gate-holds-an-index-build
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
      (with-transaction () (make-sg-thing :label "a"))
      (unwind-protect
           (is-true (%sg-held-p
                     g (lambda ()
                         (graph-db:ensure-index 'sg-thing 'label
                                                :sg-graph))))
        (graph-db:undef-index sg-thing :sg-graph :slots (label))))))

(test gate-holds-a-view-rebuild
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory :reopen t)
      (with-transaction () (make-sg-thing :label "a"))
      (is-true (%sg-held-p
                g (lambda ()
                    (graph-db::regenerate-view g 'sg-thing
                                               'sg-by-label)))))))

(defmacro with-sg-count-graph ((g) &body body)
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,g (make-graph :sg-count-graph (namestring ,dir)
                             :buffer-pool-size 1000)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors
            (graph-db::open-store-gate (graph-db::graph-gate ,g)))
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(test gate-holds-a-count-rebuild
  (with-sg-count-graph (g)
    (with-transaction () (make-sg-counted :kind "k"))
    ;; A lookup of counts that are right is a read.
    (is-false (%sg-held-p
               g (lambda ()
                   (graph-db:count-index-lookup g 'sg-counted '(kind)
                                                "k"))))
    (setf (graph-db::count-indexes-stale-p g) t)
    (let ((found nil))
      (is-true (%sg-held-p
                g (lambda ()
                    (setf found (graph-db:count-index-lookup
                                 g 'sg-counted '(kind) "k")))))
      (is (eql 1 found))
      (is-false (graph-db::count-indexes-stale-p g)))))

(test gate-holds-a-segment-reset
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
      (let ((doc (with-transaction ()
                   (make-sg-doc :title "d"
                                :embedding (%sg-embedding 1.0)))))
        (with-transaction () (graph-db:mark-deleted doc)))
      (is-true (%sg-held-p
                g (lambda ()
                    (graph-db::reset-vector-segment g 'sg-doc
                                                    'embedding))))
      (is-true (%sg-held-p
                g (lambda ()
                    (graph-db::regenerate-vector-segments g)))))))

(defun %sg-octets (file)
  "FILE's octets, or NIL when it is not there."
  (when (probe-file file)
    (with-open-file (in file :element-type '(unsigned-byte 8))
      (let ((octets (make-array (file-length in)
                                :element-type '(unsigned-byte 8))))
        (read-sequence octets in)
        octets))))

(test gate-lets-a-reading-transaction-commit
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
      (let ((id (id (with-transaction () (make-sg-thing :label "a"))))
            (mark (graph-db::load-highest-transaction-id g))
            (label nil))
        (is-false (%sg-held-p
                   g (lambda ()
                       (setf label
                             (with-transaction ()
                               (slot-value (lookup-vertex id)
                                           'label))))))
        (is (equal "a" label))
        ;; It drew an id and wrote the mark, as before.
        (is (< mark (graph-db::load-highest-transaction-id g)))))))

(test a-reading-commit-leaves-the-count-journal
  (with-sg-count-graph (g)
    (let ((journal (graph-db::count-journal-file g)))
      ;; On a fresh store it is not made.
      (with-transaction () (map-vertices #'identity g))
      (is-false (probe-file journal))
      (let ((id (id (with-transaction () (make-sg-counted :kind "k")))))
        (is-true (probe-file journal))
        (let ((before (%sg-octets journal))
              (mark (graph-db::load-highest-transaction-id g)))
          (is-false (%sg-held-p
                     g (lambda ()
                         (with-transaction () (lookup-vertex id)))))
          (is (< mark (graph-db::load-highest-transaction-id g)))
          (is (equalp before (%sg-octets journal))))
        ;; The counts are right after a commit that wrote again.
        (with-transaction () (make-sg-counted :kind "k"))
        (is (eql 2 (graph-db:count-index-lookup g 'sg-counted '(kind)
                                                "k")))))))

(test gate-lets-a-snapshot-read
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
      (with-transaction () (make-sg-thing :label "a"))
      (let ((labels nil))
        (is-false (%sg-held-p g (lambda ()
                                  (setf labels (%sg-labels g)))))
        (is (equal '("a") labels))))))

#+sbcl
(test commit-waits-inside-its-deadline
  (with-sg-graph (g)
    (let ((result nil) (gate (graph-db::graph-gate g)))
      ;; Closed for as long as the writer lives: its limit ends it.
      (graph-db::close-store-gate gate)
      (unwind-protect
           (is-true
            (%sg-ended-p
             (%sg-thread
              (lambda ()
                (setf result
                      (handler-case
                          (sb-sys:with-deadline (:seconds 0.1)
                            (with-transaction ()
                              (make-sg-thing :label "late"))
                            :committed)
                        (sb-sys:deadline-timeout () :cut)))))))
        (graph-db::open-store-gate gate))
      (is (eq :cut result))
      (is (= 0 (%sg-inside (graph-db::graph-gate g))))
      (is (= 0 (graph-db::store-gate-waiting gate)))
      (is (= 0 (graph-db::store-gate-owed gate)))
      (is (null (%sg-labels g)))
      (with-transaction () (make-sg-thing :label "after"))
      (is (equal '("after") (%sg-labels g))))))

;;; The writers that hold no manager lock (the plan's task 5).  Each is
;;; held at a closed gate; one that works in pieces passes the gate
;;; once for each piece, so that a checkpoint comes in between.

(def-vertex sg-item ()
  ((tag :type string :index t)
   (key :type string :unique t))
  :sg-graph)

(defun %sg-passes (g)
  (graph-db::store-gate-passes (graph-db::graph-gate g)))

(test gate-holds-a-schema-write
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
      ;; A class declared while the store is open.
      (is-true (%sg-held-p
                g (lambda ()
                    (eval '(def-vertex sg-late ()
                            ((note :type string))
                            :sg-graph)))))
      (is-true (graph-db::lookup-node-type-by-name 'sg-late :vertex
                                                   :graph g))
      ;; A class of another store, at its first node here.
      (is-true (%sg-held-p
                g (lambda ()
                    (graph-db::%ensure-type-in-store 'sg-counted
                                                     :vertex g))))
      (is-true (graph-db::lookup-node-type-by-name 'sg-counted :vertex
                                                   :graph g))
      (is-true (%sg-held-p g (lambda () (graph-db::update-schema g)))))))

(test gate-holds-the-views-file
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
      (is-true (%sg-held-p g (lambda () (graph-db:save-views g))))
      ;; The first install of a declared view (GH #10126).
      (let ((spec (find 'sg-by-label
                        (gethash :sg-graph
                                 graph-db::*schema-view-metadata*)
                        :key #'graph-db::view-spec-name)))
        (is-true spec)
        (is-true (%sg-held-p
                  g (lambda () (graph-db::install-view spec g))))
        (is-true (graph-db::lookup-view g 'sg-thing 'sg-by-label)))
      (is-true (%sg-held-p
                g (lambda ()
                    (graph-db:delete-view g 'sg-thing 'sg-by-label)))))))

(test gate-holds-an-index-rebuild
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
      (with-transaction () (make-sg-item :tag "t" :key "k"))
      (dolist (rebuild (list #'graph-db::rebuild-secondary-indexes
                             #'graph-db::rebuild-unique-indexes
                             #'graph-db::drop-unique-indexes))
        (is-true (%sg-held-p g (lambda () (funcall rebuild g)))))
      ;; Dropped above: built again, it refuses a second "k".
      (graph-db::rebuild-unique-indexes g)
      (signals error
        (with-transaction () (make-sg-item :tag "u" :key "k"))))))

(defun %sg-docs (count)
  (with-transaction ()
    (dotimes (i count)
      (make-sg-doc :title (format nil "d~D" i)
                   :embedding (%sg-embedding (float i))))))

(test gate-holds-a-segment-rebuild
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
      (%sg-docs 3)
      (is-true (%sg-held-p
                g (lambda ()
                    (graph-db::rebuild-vector-segment g 'sg-doc
                                                      'embedding))))
      (let ((segment (gethash (cons 'sg-doc 'embedding)
                              (graph-db::vector-segments g))))
        (is-true segment)
        (is-true (%sg-held-p
                  g (lambda ()
                      (graph-db:presize-vector-segment segment
                                                       5000))))
        (is (<= 5000 (graph-db::segment-capacity segment)))))))

(test the-batched-segment-rebuild-passes-the-gate-in-pieces
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
      (%sg-docs 40)
      (let ((key (cons 'sg-doc 'embedding)))
        ;; As a store that never filled the segment.
        (let ((old (gethash key (graph-db::vector-segments g))))
          (remhash key (graph-db::vector-segments g))
          (graph-db::close-vector-segment old)
          (graph-db::%delete-file
           (graph-db::%segment-file g 'sg-doc 'embedding)))
        (is-true (%sg-held-p
                  g (lambda ()
                      (graph-db:rebuild-vector-segment-batched
                       g 'sg-doc 'embedding))))
        ;; Nothing left to insert, so nothing is held.
        (is-false (%sg-held-p
                   g (lambda ()
                       (graph-db:rebuild-vector-segment-batched
                        g 'sg-doc 'embedding))))
        ;; Again from nothing, with a checkpoint's close and open
        ;; between two insertions: the writer is outside the gate.
        (let ((old (gethash key (graph-db::vector-segments g))))
          (remhash key (graph-db::vector-segments g))
          (graph-db::close-vector-segment old)
          (graph-db::%delete-file
           (graph-db::%segment-file g 'sg-doc 'embedding)))
        (let* ((gate (graph-db::graph-gate g))
               (passes (%sg-passes g))
               (between (bt:make-semaphore))
               (go-on (bt:make-semaphore))
               (calls 0)
               (writer
                 (%sg-thread
                  (lambda ()
                    (graph-db:rebuild-vector-segment-batched
                     g 'sg-doc 'embedding :batch-size 10
                     :progress-fn
                     (lambda (done seen)
                       (declare (ignore done seen))
                       (when (= 1 (incf calls))
                         (bt:signal-semaphore between)
                         (bt:wait-on-semaphore go-on
                                               :timeout 10))))))))
          (is-true (bt:wait-on-semaphore between :timeout 10))
          (let ((closer (%sg-thread
                         (lambda ()
                           (graph-db::close-store-gate gate)
                           (graph-db::open-store-gate gate)))))
            (is-true (%sg-ended-p closer 2)))
          (bt:signal-semaphore go-on)
          (is-true (%sg-ended-p writer))
          (is (<= 40 (- (%sg-passes g) passes))))))))

(test gc-heap-passes-the-gate-in-pieces
  (with-sg-graph (g)
    (with-transaction () (make-sg-thing :label "kept"))
    ;; 3,000 allocations that nothing refers to.
    (dotimes (i 3000)
      (graph-db::allocate (graph-db::heap g) 64))
    (let ((passes (%sg-passes g)))
      (is-true (%sg-held-p g (lambda () (graph-db::gc-heap g))))
      ;; Runs of at most 1,024 frees.
      (is (<= 3 (- (%sg-passes g) passes)))
      (is (equal '("kept") (%sg-labels g))))
    ;; With nothing to free it enters no gate.
    (let ((passes (%sg-passes g)))
      (is-false (%sg-held-p g (lambda () (graph-db::gc-heap g))))
      (is (= passes (%sg-passes g))))))

(def-edge sg-link ()
  ()
  :sg-graph)

(test gate-holds-a-compaction
  (with-sg-graph (g)
    (let (a b)
      (with-transaction ()
        (setf a (make-sg-thing :label "a")
              b (make-sg-thing :label "b"))
        (make-sg-link :from a :to b))
      (with-transaction () (graph-db:mark-deleted b)))
    (is-true (%sg-held-p g (lambda () (graph-db::compact-edges g))))
    (is-true (%sg-held-p g (lambda () (graph-db::compact-vertices g))))
    (is (equal '("a") (%sg-labels g)))))

(test a-dump-replay-passes-the-gate-in-pieces
  (with-temp-directory (source)
    (let ((from (make-graph :sg-other (namestring source)
                            :buffer-pool-size 1000))
          (dump nil))
      (unwind-protect
           (let ((*graph* from))
             (with-transaction ()
               (dotimes (i 25)
                 (make-sg-thing :label (format nil "l~2,'0D" i)
                                :graph from)))
             (graph-db:snapshot from)
             (setf dump (graph-db::find-newest-snapshot
                         (format nil "~Atxn-log/" (namestring source)))))
        (close-graph from :snapshot-p nil))
      (is-true dump)
      (with-sg-graph (g)
        (let ((passes (%sg-passes g)))
          (is-true (%sg-held-p
                    g (lambda ()
                        (let ((graph-db::*restore-objects-per-transaction*
                                10))
                          (graph-db::recreate-graph
                           g dump :package-name :graph-db/test)))))
          ;; Three batches of ten at most.
          (is (<= 3 (- (%sg-passes g) passes)))
          (is (= 25 (length (%sg-labels g)))))))))

(test gate-holds-the-migration-record
  (with-sg-graph (g)
    ;; Steps of its own, bound in each writer's thread too.
    (let ((steps (make-hash-table :test 'equal)))
      (let ((graph-db:*store-migrations* steps))
        (def-store-migration "sg-step" :phase :before-serving
          :pending-p (constantly nil) :run (constantly t)))
      (is-true (%sg-held-p
                g (lambda ()
                    (let ((graph-db:*store-migrations* steps))
                      (graph-db::stamp-store-migration-record g)))))
      (graph-db::%delete-file
       (merge-pathnames "migrations.sexp" (graph-db::location g)))
      (is-true (%sg-held-p
                g (lambda ()
                    (let ((graph-db:*store-migrations* steps))
                      (graph-db:migrate-store g)))))
      (is (equal '("sg-step")
                 (mapcar #'first
                         (getf (graph-db::read-store-migration-record
                                (graph-db::location g))
                               :done)))))))

(defun %sg-peer (path role memory)
  (if memory
      (%ml-make-peer path role)
      (%pf-make path role)))

(defmacro with-sg-peer ((g role memory) &body body)
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,g (%sg-peer (namestring ,dir) ,role ,memory)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors
            (graph-db::open-store-gate (graph-db::graph-gate ,g)))
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(test gate-holds-a-peers-sidecars
  (dolist (memory '(nil t))
    (with-sg-peer (g :hub memory)
      (is-true (%sg-held-p
                g (lambda ()
                    (graph-db::peer-observe-lamport
                     g (+ 100 (graph-db::lamport-counter g))))))
      ;; One that moves nothing writes nothing, and is not held.
      (is-false (%sg-held-p
                 g (lambda () (graph-db::peer-observe-lamport g 1))))
      (is-true (%sg-held-p
                g (lambda ()
                    (graph-db::record-peer-rejection
                     g (graph-db::make-peer-rejection
                        :op-id (id16 1) :origin (id16 1) :lamport 1
                        :device-seq 1 :condition "C" :message "M")))))
      (is (= 1 (length (graph-db::get-peer-rejections g))))
      (is-true (%sg-held-p
                g (lambda () (graph-db::clear-peer-rejections g))))
      (graph-db::record-peer-conflict
       g (graph-db::make-peer-conflict
          :node-id (id16 7) :slot :name :bucket :safety
          :kept-value "a" :loser-value "b" :op-id (id16 8)))
      (let ((conflict (first (graph-db::get-peer-conflicts g))))
        (is-true conflict)
        (is-true (%sg-held-p
                  g (lambda ()
                      (graph-db::resolve-peer-conflict g conflict)))))
      (is-true (%sg-held-p
                g (lambda ()
                    (graph-db::clear-resolved-peer-conflicts g))))
      (is (= 0 (graph-db::count-peer-conflicts g
                                               :include-resolved t))))))

(test gate-holds-a-devices-cursor-and-ack
  (dolist (memory '(nil t))
    (with-sg-peer (g :device memory)
      (is-true (%sg-held-p
                g (lambda () (graph-db::persist-peer-pull-cursor 5 g))))
      (is (= 5 (graph-db::load-peer-pull-cursor g)))
      (is-true (%sg-held-p
                g (lambda () (graph-db::persist-peer-push-ack 6 g))))
      (is (= 6 (graph-db::load-peer-push-ack g))))))

;;; Two files are written outside the gate, each so that a copy taken
;;; meanwhile has the old contents or the new.

(test policy-is-replaced-whole
  (with-sg-graph (g)
    (let* ((root (graph-db::location g))
           (file (graph-db::%policy-file root))
           (stop nil) (short nil) (reads 0))
      (graph-db:set-store-recovery-policy root :authored)
      (let ((reader (%sg-thread
                     (lambda ()
                       (loop until stop
                             do (let ((octets (%sg-octets file)))
                                  (incf reads)
                                  (unless (member (length octets)
                                                  '(9 10))
                                    (setf short (length octets)))))))))
        ;; ":AUTHORED" and ":DERIVABLE", nothing between.
        (dotimes (i 300)
          (graph-db:set-store-recovery-policy
           root (if (evenp i) :derivable :authored)))
        (setf stop t)
        (is-true (%sg-ended-p reader))
        (is (null short))
        (is (plusp reads)))
      ;; It enters no gate.
      (is-false (%sg-held-p
                 g (lambda ()
                     (graph-db:set-store-recovery-policy root
                                                         :derivable))))
      (is (eq :derivable (graph-db:store-recovery-policy root)))
      (is-false (probe-file (format nil "~A.tmp" (namestring file)))))))

(test disclosure-is-flushed
  (with-ds-hub (hub restart)
    (is-true (functionp #'restart))
    (ds-register hub)
    (let ((events '())
          (id (id (with-transaction ()
                    (make-g-person :name "n" :age 5)))))
      (with-flushes-recorded (events)
        (is-false (%sg-held-p
                   hub (lambda ()
                         (graph-db::disclose-nodes hub *ds-origin*
                                                   (list id))))))
      ;; Its .tmp, before the rename puts it in place.
      (is-true (find-if (lambda (event)
                          (and (eq :file (first event))
                               (search "disclosed/" (second event))))
                        events)
               "the list itself is not flushed: ~S" events)
      (is-true (find-if (lambda (event)
                          (and (eq :directory (first event))
                               (search "disclosed" (second event))))
                        events)
               "its directory is not flushed: ~S" events))))

(test close-does-not-walk-disclosed
  (with-ds-hub (hub restart)
    (is-true (functionp #'restart))
    (ds-register hub)
    (let ((id (id (with-transaction ()
                    (make-g-person :name "n" :age 5)))))
      (graph-db::disclose-nodes hub *ds-origin* (list id)))
    (let ((root (graph-db::location hub)))
      (is-true (probe-file (merge-pathnames "disclosed/" root)))
      (is-false (find-if (lambda (file) (search "disclosed/" file))
                         (graph-db::%held-files root)))
      (is-true (member "disclosed" graph-db::*unheld-names*
                       :test #'string=)))))

;;; No read grows the type index (the plan's task 6).  A scan of a
;;; type whose id is past the table used to extend vertex-index.dat:
;;; a read that writes, which a closed gate would have to hold.

(test a-read-past-the-type-index-grows-nothing
  (with-temp-type-index (idx heap)
    (let* ((capacity (graph-db::type-index-capacity idx))
           (table (graph-db::type-index-table idx))
           (length (graph-db::mapped-file-length table))
           (past (+ capacity 5)))
      (let ((list (get-type-index-list idx past)))
        (is-true list)
        (is (null (index-list-keys list))))
      (is (= capacity (graph-db::type-index-capacity idx)))
      (is (= length (graph-db::mapped-file-length table)))
      (is-false (gethash past (graph-db::type-index-cache idx)))
      ;; A write grows it, and a later read sees what was written.
      (let ((id (gen-id)))
        (type-index-push id past idx)
        (is (< capacity (graph-db::type-index-capacity idx)))
        (is (< length (graph-db::mapped-file-length table)))
        (is-true (key-in-list-p id (get-type-index-list idx past)))
        ;; One below the table's end is read as before.
        (is (null (index-list-keys
                   (get-type-index-list idx (1- capacity)))))))))

(test gate-lets-a-scan-past-the-table
  ;; As while a checkpoint holds the gate closed: a write to the
  ;; store's type index would signal.
  (with-sg-graph (g)
    (with-transaction () (make-sg-thing :label "a"))
    (let* ((index (graph-db::vertex-index g))
           (past (+ 5 (graph-db::type-index-capacity index)))
           (file (merge-pathnames "vertex-index.dat"
                                  (graph-db::location g)))
           (length (length (%sg-octets file))))
      (let ((graph-db::*tripwire-roots*
              (list (graph-db::%store-root (graph-db::location g)))))
        (is-false (%sg-passed-error
                   (lambda ()
                     (is (null (index-list-keys
                                (get-type-index-list index past))))))))
      (is (= length (length (%sg-octets file))))
      (is (equal '("a") (%sg-labels g))))))

;;; The tripwire's check in the writers of whole files, and what the
;;; three conditions say.

(test tripwire-catches-a-whole-file-write
  (with-sg-graph (g)
    (let ((graph-db::*tripwire-roots*
            (list (graph-db::%store-root (graph-db::location g))))
          (steps (make-hash-table :test 'equal)))
      (let ((graph-db:*store-migrations* steps))
        (def-store-migration "sg-trip" :phase :before-serving
          :pending-p (constantly nil) :run (constantly t))
        (dolist (write (list (lambda () (graph-db:save-views g))
                             (lambda ()
                               (graph-db::save-schema
                                (graph-db::schema g) g))))
          (is-true (%sg-passed-error write)))
        ;; No checkpoint holds the migration record: its write is
        ;; flushed instead, and passes (GH #10120, decision 4).
        (is-false (%sg-passed-error
                   (lambda ()
                     (graph-db::stamp-store-migration-record g)))))))
  (with-sg-peer (g :device nil)
    (let ((graph-db::*tripwire-roots*
            (list (graph-db::%store-root (graph-db::location g)))))
      (loop for (name write)
              in (list
                  (list "the cursor"
                        (lambda ()
                          (graph-db::persist-peer-pull-cursor 5 g)))
                  (list "the ack"
                        (lambda ()
                          (graph-db::persist-peer-push-ack 6 g)))
                  (list "the clock"
                        (lambda ()
                          (graph-db::peer-observe-lamport
                           g (+ 100 (graph-db::lamport-counter g)))))
                  (list "the stamps' log"
                        (lambda ()
                          (graph-db::apply-stamp-changes
                           g (list (list (id16 9) 1 (id16 1)
                                         :title))))))
            do (is-true (%sg-passed-error write)
                        "a write of ~A passed" name))
      ;; Nor the rejections (GH #10120, decision 4).
      (is-false (%sg-passed-error
                 (lambda () (graph-db::clear-peer-rejections g))))))
  ;; With no root listed each of them writes.
  (with-sg-peer (g :device nil)
    (graph-db::persist-peer-pull-cursor 5 g)
    (is (= 5 (graph-db::load-peer-pull-cursor g)))))

(test the-gates-conditions-say-what-to-do
  (with-sg-graph (g)
    (flet ((says (condition &rest words)
             (let ((text (princ-to-string condition)))
               (every (lambda (word) (search word text)) words))))
      (is-true (says (make-condition
                      'graph-db:checkpoint-inside-write-error)
                     "inside a write" "manager lock"))
      (is-true (says (make-condition 'graph-db::gate-order-error
                                     :lock 'graph-db::views-lock
                                     :graph g)
                     "VIEWS-LOCK" "entered first"))
      (is-true (says (make-condition 'graph-db::gate-passed-error
                                     :path "/a/heap.dat")
                     "/a/heap.dat" "gate"))
      (is-true (says (make-condition 'graph-db::gate-passed-error
                                     :files '("heap.dat" "views.dat"))
                     "heap.dat, views.dat")))))

(test gate-holds-a-replays-delete
  ;; REPLAY on an open store first deletes its migration record.
  (with-sg-graph (g)
    (with-temp-directory (empty)
      (let ((steps (make-hash-table :test 'equal))
            (record (merge-pathnames "migrations.sexp"
                                     (graph-db::location g))))
        (let ((graph-db:*store-migrations* steps))
          (graph-db::stamp-store-migration-record g))
        (is-true (probe-file record))
        (is-true (%sg-held-p
                  g (lambda ()
                      (graph-db:replay g (namestring empty)
                                       :graph-db/test
                                       :check-integrity-p nil))))
        (is-false (probe-file record))))))

;;; The floor of the log while a checkpoint comes into place: its two
;;; slots are read under no lock (the review of the branch, I4).

(defclass sg-racing-graph (graph-db::graph) ())

(defvar *sg-after-a-read* nil
  "A function to call once, after the next read of either slot.")

(defun %sg-after-a-read ()
  (let ((then *sg-after-a-read*))
    (when then
      (setf *sg-after-a-read* nil)
      (funcall then))))

(defmethod graph-db:graph-checkpoint-id :after ((g sg-racing-graph))
  (%sg-after-a-read))

(defmethod graph-db::checkpoint-pending-id :after ((g sg-racing-graph))
  (%sg-after-a-read))

(test the-logs-floor-sees-a-checkpoint-that-comes-into-place
  ;; Between the two reads the checkpoint sets its id and stops being
  ;; pending: the floor is its id, never none.
  (let ((g (allocate-instance (find-class 'sg-racing-graph))))
    (setf (slot-value g 'graph-db::checkpoint-id) nil
          (slot-value g 'graph-db::checkpoint-pending) 5)
    (let ((*sg-after-a-read*
            (lambda ()
              (setf (slot-value g 'graph-db::checkpoint-id) 5
                    (slot-value g 'graph-db::checkpoint-pending) nil))))
      (is (eql 5 (graph-db::checkpoint-log-floor g))))
    ;; And both set, neither, and one alone.
    (setf (slot-value g 'graph-db::checkpoint-id) 3
          (slot-value g 'graph-db::checkpoint-pending) 7)
    (is (eql 3 (graph-db::checkpoint-log-floor g)))
    (setf (slot-value g 'graph-db::checkpoint-pending) nil)
    (is (eql 3 (graph-db::checkpoint-log-floor g)))
    (setf (slot-value g 'graph-db::checkpoint-id) nil)
    (is (null (graph-db::checkpoint-log-floor g)))))
