;;;; Tests for the buffer pool (buffer-pool.lisp): the paths a suite that
;;;; starts the process-wide pool once never reaches (#604).
;;;;
;;;; A test that asserts exact free-list lengths binds a private
;;;; *BUFFER-POOL* in its own thread, out of the monitor thread's reach; a
;;;; test that stops or resizes the live pool restores it as it found it.

(in-package #:graph-db/test)

(def-suite buffer-pool-suite
  :description "buffer pool: start, refill, forced GC, misses, resize, stop."
  :in graph-db-suite)

(in-suite buffer-pool-suite)

(defun bp-private-pool ()
  "A pool table shaped as INIT-BUFFER-POOL builds it, every class empty."
  (let ((pool (make-hash-table :test 'eq)))
    (dolist (class graph-db::+buffer-pool-classes+ pool)
      (setf (gethash class pool) (list nil)))))

(defun bp-class-length (class)
  "The length of CLASS's free list in the *BUFFER-POOL* this thread sees."
  (length (first (gethash class graph-db::*buffer-pool*))))

(defun bp-counters ()
  "Every miss counter of *BUFFER-POOL-STATS*, in slot order."
  (let ((s graph-db::*buffer-pool-stats*))
    (list (graph-db::bps-buffer-8 s) (graph-db::bps-buffer-16 s)
          (graph-db::bps-buffer-20 s) (graph-db::bps-buffer-24 s)
          (graph-db::bps-buffer-36 s) (graph-db::bps-pcons s)
          (graph-db::bps-skip-node s) (graph-db::bps-vertex s)
          (graph-db::bps-edge s))))

(defun bp-check-targets ()
  "Check that every class holds exactly its target at *BUFFER-POOL-SIZE*."
  (dolist (class graph-db::+buffer-pool-classes+)
    (is (= (if (member class '(:pcons :skip-node 16))
               (* 10 graph-db::*buffer-pool-size*)
               graph-db::*buffer-pool-size*)
           (graph-db::buffer-pool-class-target class)
           (bp-class-length class)))))

(test a-second-pool-start-is-refused
  "A second start fails without replacing the running pool."
  (graph-db::ensure-buffer-pool 1000)
  (let ((thread graph-db::*buffer-pool-thread*)
        (pool graph-db::*buffer-pool*)
        (size graph-db::*buffer-pool-size*))
    (signals error (graph-db::init-buffer-pool 10))
    (is (eq thread graph-db::*buffer-pool-thread*))
    (is (eq pool graph-db::*buffer-pool*))
    (is (= size graph-db::*buffer-pool-size*))))

(test the-monitor-refills-each-class-to-its-target
  "The monitor fills every class with objects of the expected type."
  (let ((graph-db::*buffer-pool* (bp-private-pool))
        (graph-db::*buffer-pool-stats* (graph-db::make-buffer-pool-stats))
        (graph-db::*buffer-pool-size* 5)
        (graph-db::*allow-force-gc-p* nil))
    (graph-db::monitor-buffer-pool)
    (bp-check-targets)
    (dolist (class graph-db::+buffer-pool-classes+)
      (dolist (item (first (gethash class graph-db::*buffer-pool*)))
        (cond ((integerp class)
               (is (typep item '(vector (unsigned-byte 8))))
               (is (= class (length item))))
              ((eq class :vertex) (is (typep item 'graph-db::vertex)))
              ((eq class :edge) (is (typep item 'graph-db::edge))))))))

(test a-forced-gc-replaces-the-refill
  "Low free memory causes collection instead of refill (#607)."
  (let ((graph-db::*buffer-pool* (bp-private-pool))
        (graph-db::*buffer-pool-stats* (graph-db::make-buffer-pool-stats))
        (graph-db::*buffer-pool-size* 5)
        (graph-db::*allow-force-gc-p* t))
    (let ((graph-db::*free-memory-low-water-mark* most-positive-fixnum)
          #+sbcl (epoch sb-kernel::*gc-epoch*))
      (graph-db::monitor-buffer-pool)
      #+sbcl (is (not (eq epoch sb-kernel::*gc-epoch*)))
      (dolist (class graph-db::+buffer-pool-classes+)
        (is (zerop (bp-class-length class)))))
    (let ((graph-db::*free-memory-low-water-mark* -1))
      (graph-db::monitor-buffer-pool)
      (bp-check-targets))))

(test a-pool-miss-makes-and-counts-a-fresh-buffer
  "Misses allocate and count; a hit returns the stored buffer unchanged."
  (graph-db::ensure-buffer-pool 1000)
  (let ((graph-db::*buffer-pool* (bp-private-pool))
        (graph-db::*buffer-pool-stats* (graph-db::make-buffer-pool-stats))
        (graph-db::*buffer-pool-size* 1))
    #+ecl (setf (gethash :vertex graph-db::*buffer-pool*) (list nil)
                (gethash :edge graph-db::*buffer-pool*) (list nil))
    (loop for size in '(8 16 20 24 36)
          for index from 0 do
      (let ((before (bp-counters))
            (buffer (graph-db::get-buffer size)))
        (is (typep buffer '(vector (unsigned-byte 8))))
        (is (= size (length buffer)))
        (is (every #'zerop buffer))
        (incf (nth index before))
        (is (equal before (bp-counters)))))
    (loop for getter in (list #'graph-db::get-pcons-buffer
                              #'graph-db::get-skip-node-buffer
                              #'graph-db::get-vertex-buffer
                              #'graph-db::get-edge-buffer)
          for type in '(graph-db::pcons graph-db::skip-node
                        graph-db::vertex graph-db::edge)
          for index from 5 do
      (let ((before (bp-counters)) (object (funcall getter)))
        (is (typep object type))
        (incf (nth index before))
        (is (equal before (bp-counters)))))
    (let ((buffer (make-array 16 :element-type '(unsigned-byte 8)))
          (before (bp-counters)))
      (push buffer (first (gethash 16 graph-db::*buffer-pool*)))
      (is (eq buffer (graph-db::get-buffer 16)))
      (is (zerop (bp-class-length 16)))
      (is (equal before (bp-counters))))))

(test resizing-converges-each-class-to-its-target
  "Growing fills and shrinking trims each class to its target."
  (graph-db::ensure-buffer-pool 1000)
  (let ((graph-db::*buffer-pool* (bp-private-pool))
        (graph-db::*buffer-pool-stats* (graph-db::make-buffer-pool-stats))
        (graph-db::*buffer-pool-size* 1))
    (is (= 4 (graph-db::set-buffer-pool-size 4 :gc nil)))
    (is (= 4 graph-db::*buffer-pool-size*))
    (bp-check-targets)
    (is (= 2 (graph-db::set-buffer-pool-size 2 :gc nil)))
    (bp-check-targets)
    (signals type-error (graph-db::set-buffer-pool-size 0))
    (is (= 2 graph-db::*buffer-pool-size*))))

(test shrinking-the-live-pool-releases-its-buffers
  "SET-BUFFER-POOL-SIZE trims the live pool to its targets at once, and
growing it back tops every class up to at least its target."
  (graph-db::ensure-buffer-pool 1000)
  (let ((size graph-db::*buffer-pool-size*))
    (unwind-protect
         (progn
           ;; the monitor refills a class under 1000 once a second: let a
           ;; refill begun by an earlier test finish before counting
           (sleep 2)
           (is (= 3 (graph-db::set-buffer-pool-size 3)))
           (is (= 3 graph-db::*buffer-pool-size*))
           (bp-check-targets)
           (graph-db::set-buffer-pool-size size :gc nil)
           ;; the monitor may add to a class meanwhile, never take from it
           (dolist (class graph-db::+buffer-pool-classes+)
             (is (<= (graph-db::buffer-pool-class-target class)
                     (bp-class-length class)))))
      (graph-db::set-buffer-pool-size size :gc nil))))

(defun bp-stop (&optional bind-nil)
  "STOP-BUFFER-POOL in a thread of its own; an error if it takes over 10 s.
BIND-NIL runs it with no pool thread at all."
  (let ((done (bt:make-semaphore)) (failure nil))
    (bt:make-thread
     (lambda ()
       (unwind-protect
            (handler-case
                (if bind-nil
                    (let ((graph-db::*buffer-pool-thread* nil))
                      (graph-db::stop-buffer-pool))
                    (graph-db::stop-buffer-pool))
              (error (condition) (setf failure condition)))
         (bt:signal-semaphore done))))
    (unless (bt:wait-on-semaphore done :timeout 10)
      (error "Stopping the buffer pool timed out"))
    (when failure (error failure))))

(def-vertex bp-test-node () ((label :type string)) :bp-test-graph)
(def-edge bp-test-link () ((bp-mark :type integer)) :bp-test-graph)

(test a-stopped-pool-serves-fresh-objects
  "A stopped pool serves fresh objects and a graph can operate without it."
  (let ((running (graph-db::buffer-pool-running-p))
        (size graph-db::*buffer-pool-size*))
    (unwind-protect
         (progn
           (graph-db::ensure-buffer-pool 1000)
           (bp-stop)
           (is (not (graph-db::buffer-pool-running-p)))
           (bp-stop)
           (bp-stop t)
           (let ((before (bp-counters)))
             (let ((buffer (graph-db::get-buffer 16)))
               (is (typep buffer '(vector (unsigned-byte 8))))
               (is (= 16 (length buffer)))
               (is (every #'zerop buffer)))
             (is (typep (graph-db::get-vertex-buffer) 'graph-db::vertex))
             (is (typep (graph-db::get-edge-buffer) 'graph-db::edge))
             (is (typep (graph-db::get-skip-node-buffer)
                        'graph-db::skip-node))
             (is (typep (graph-db::get-pcons-buffer) 'graph-db::pcons))
             (is (equal before (bp-counters))))
           (let ((lengths (mapcar #'bp-class-length
                                  graph-db::+buffer-pool-classes+)))
             (is (= 7 (graph-db::set-buffer-pool-size 7 :gc nil)))
             (is (= 7 graph-db::*buffer-pool-size*))
             (is (equal lengths (mapcar #'bp-class-length
                                       graph-db::+buffer-pool-classes+))))
           (with-temp-directory (dir)
             (let ((g nil) a-id b-id e-id)
               (unwind-protect
                    (progn
                      (setf g (make-graph :bp-test-graph (namestring dir)
                                          :buffer-pool-p nil))
                      (is (not (graph-db::buffer-pool-running-p)))
                      (let ((*graph* g))
                        (with-transaction ()
                          (let* ((a (make-bp-test-node :label "a"))
                                 (b (make-bp-test-node :label "b"))
                                 (e (make-bp-test-link :from a :to b
                                                       :bp-mark 42)))
                            (setf a-id (id a) b-id (id b) e-id (id e)))))
                      (let* ((graph-db::*cache-enabled* nil)
                             (a (lookup-vertex a-id :graph g))
                             (b (lookup-vertex b-id :graph g))
                             (e (lookup-edge e-id :graph g)))
                        (is (and a b e))
                        (is (string= "a" (slot-value a 'label)))
                        (is (string= "b" (slot-value b 'label)))
                        (is (= 42 (slot-value e 'bp-mark)))
                        (is (not (equalp a-id b-id)))
                        (is (not (equalp a-id graph-db::+null-key+)))
                        (is (not (equalp b-id graph-db::+null-key+)))
                        (is (equalp a-id (graph-db::from e)))
                        (is (equalp b-id (graph-db::to e))))
                      ;; the twin: an open, not a make, without the pool
                      (close-graph g :snapshot-p nil)
                      (setf g nil
                            g (open-graph :bp-test-graph (namestring dir)
                                          :buffer-pool-p nil))
                      (is (not (graph-db::buffer-pool-running-p)))
                      (let ((graph-db::*cache-enabled* nil))
                        (is (string= "a" (slot-value
                                          (lookup-vertex a-id :graph g)
                                          'label)))
                        (is (= 42 (slot-value (lookup-edge e-id :graph g)
                                              'bp-mark)))))
                 (when g (close-graph g :snapshot-p nil))
                 (collect-garbage))))
           (graph-db::ensure-buffer-pool (if running size 1000))
           (is (graph-db::buffer-pool-running-p)))
      (if running
          (progn
            (graph-db::ensure-buffer-pool size)
            (graph-db::set-buffer-pool-size size :gc nil))
          (progn
            (when (graph-db::buffer-pool-running-p) (bp-stop))
            (graph-db::set-buffer-pool-size size :gc nil))))))
