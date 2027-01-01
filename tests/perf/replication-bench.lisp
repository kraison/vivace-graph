;;;; Replication, peer-sync and view-walk benches (GH #574).
;;;;
;;;; The second end of a replication bench runs in a child image: one image
;;;; cannot hold a master and its slave, or a hub and its device
;;;; (tests/replication/README.md).  The child loads this checkout's
;;;; graph-db/perf-test, so both ends define one schema in one order.
;;;; Only calls that f76d66a also has are used, so the one file measures
;;;; both sides of #574's comparison.  Entry: RUN-REPLICATION-BENCH, or
;;;; tests/perf/run-bench.sh with a bench's name.

(in-package #:graph-db/perf-test)

(defparameter *rb-wait* 600
  "Seconds one end waits for the other before it gives up.")

(defparameter *rb-key* "bench-secret")

;;; ---------------------------------------------------------------------------
;;; The two ends: flag files in a work directory, as the two-process tests
;;; ---------------------------------------------------------------------------

(defun %rb-file (work name)
  (merge-pathnames name work))

(defun %rb-write (work name &optional (form t))
  "Write FORM to WORK's file NAME, whole: it is renamed in from a part."
  (let ((part (%rb-file work (concatenate 'string name ".part"))))
    (with-open-file (s part :direction :output :if-exists :supersede)
      (with-standard-io-syntax
        (prin1 form s)))
    ;; Both names have a type, so RENAME-FILE merges none in.
    (rename-file part (%rb-file work name))))

(defun %rb-read (work name)
  (with-open-file (s (%rb-file work name))
    (with-standard-io-syntax
      (let ((*read-eval* nil))
        (read s)))))

(defun %rb-poll (predicate what &key process)
  "Call PREDICATE until it returns true, and return that.  Signals an error
after *RB-WAIT* seconds, or once PROCESS, the child, has exited."
  (let ((deadline (+ (get-internal-real-time)
                     (* *rb-wait* internal-time-units-per-second))))
    (loop
      (let ((value (funcall predicate)))
        (when value
          (return value)))
      (when (and process (not (uiop:process-alive-p process)))
        (error "The child exited while waiting for ~A." what))
      (when (> (get-internal-real-time) deadline)
        (error "Nothing for ~A after ~D s." what *rb-wait*))
      (sleep 0.002))))

(defun %rb-await (work name &key process)
  "Wait for WORK's file NAME, and return what it holds."
  (%rb-poll (lambda ()
              (and (probe-file (%rb-file work name))
                   (list (%rb-read work name))))
            name :process process)
  (%rb-read work name))

(defun %rb-globals (directory)
  "A system directory of DIRECTORY's own, set and not bound: replication
threads see only global values (tests/replication/master.lisp)."
  (setf graph-db::*system-directory*
        (namestring (ensure-directories-exist directory))
        graph-db::*type-registry* nil
        graph-db::*system-clock* nil)
  (log:config :error))

(defun %rb-port ()
  (+ 20000 (random 20000 (make-random-state t))))

(defun %rb-spawn (work role config)
  "Start the child image that plays ROLE, with CONFIG; return its process."
  (let ((root (namestring (asdf:system-source-directory :graph-db))))
    (%rb-write work "config.sexp"
               (list* :role role :root root config))
    (uiop:launch-program
     (list #+sbcl (namestring sb-ext:*runtime-pathname*) #-sbcl "sbcl"
           "--dynamic-space-size" "4096" "--non-interactive"
           "--eval" "(require :asdf)"
           "--eval" "(unless (find-package :ql)
                       (load (merge-pathnames \"quicklisp/setup.lisp\"
                                              (user-homedir-pathname))))"
           "--eval" (format nil "(asdf:initialize-source-registry
                                  '(:source-registry (:directory ~S)
                                    :inherit-configuration))"
                            root)
           "--eval" "(ql:quickload \"graph-db/perf-test\" :silent t)"
           "--eval" (format nil "(graph-db/perf-test::%rb-child ~S)"
                            (namestring work)))
     :output (namestring (%rb-file work "child.log"))
     :if-output-exists :supersede
     :error-output :output)))

(defun %rb-finish (work process)
  "Tell the child to close, and wait a minute for it to exit."
  (when process
    (ignore-errors (%rb-write work "close.sexp"))
    (ignore-errors
     (let ((*rb-wait* 60))
       (%rb-poll (lambda () (not (uiop:process-alive-p process)))
                 "the child to exit")))
    (when (uiop:process-alive-p process)
      (uiop:terminate-process process :urgent t))))

(defun %rb-child (work)
  "The child image: play the role WORK's config names, then exit."
  (let ((code 1)
        (work (pathname work)))
    (unwind-protect
         (handler-case
             (handler-bind ((error (lambda (c)
                                     (format t "~&CHILD ERROR: ~A~%" c)
                                     (uiop:print-backtrace :count 30))))
               (let ((config (%rb-read work "config.sexp"))
                     (root (namestring
                            (asdf:system-source-directory :graph-db))))
                 (unless (equal root (getf config :root))
                   (error "The child loaded ~A, not ~A."
                          root (getf config :root)))
                 (%rb-globals (merge-pathnames "system-child/" work))
                 (ecase (getf config :role)
                   (:slave (%rb-slave work config))
                   (:device (%rb-device work config)))
                 (setf code 0)))
           (error () nil))
      (finish-output)
      (uiop:quit code))))

;;; ---------------------------------------------------------------------------
;;; Shared helpers
;;; ---------------------------------------------------------------------------

(defun %rb-in-range (g lo hi)
  "The p-nodes of G whose VAL is in [LO, HI)."
  (let ((out '()))
    (map-vertices (lambda (v)
                    (let ((x (slot-value v 'val)))
                      (when (and (<= lo x) (< x hi))
                        (push v out))))
                  g :vertex-type 'p-node)
    out))

(defun %rb-edit (nodes slot fn &key (batch 100))
  "Save each of NODES with SLOT set to (FN node), BATCH to a transaction.
Returns how many."
  (let ((count (length nodes)))
    (loop while nodes
          do (with-transaction ()
               (loop repeat batch
                     while nodes
                     do (let* ((node (pop nodes))
                               (v (copy node)))
                          (setf (slot-value v slot) (funcall fn node))
                          (save v)))))
    count))

(defun %rb-marker (label)
  "Commit a p-node of LABEL, alone; return its string id."
  (let (marker)
    (with-transaction ()
      (setf marker (make-p-node :val -3 :label label)))
    (string-id marker)))

;;; ---------------------------------------------------------------------------
;;; A master's transactions reaching its slave
;;; ---------------------------------------------------------------------------

(defun %rb-insert-chains (txns per)
  "TXNS transactions of PER p-nodes joined in a chain; return their ids."
  (let ((ids '()))
    (dotimes (i txns)
      (with-transaction ()
        (let ((prev nil))
          (dotimes (k per)
            (let ((v (make-p-node :val (+ (* i per) k) :label "c")))
              (when prev
                (make-p-knows :from prev :to v))
              (push (id v) ids)
              (setf prev v))))))
    (coerce (nreverse ids) 'vector)))

(defun %rb-mixed-commits (txns ids)
  "TXNS transactions, each of three updates, of IDS in turn, and two
creates."
  (let ((j 0)
        (n (length ids)))
    (dotimes (i txns)
      (with-transaction ()
        (dotimes (k 3)
          (let ((v (copy (lookup-vertex (aref ids (mod j n))))))
            (setf (slot-value v 'label) "u")
            (save v)
            (incf j)))
        (dotimes (k 2)
          (make-p-node :val -4 :label "live"))))))

(defun bench-slave-replication ()
  "A master's transactions reaching a slave in a child image, over a
loopback socket.  SLAVE-CATCHUP: the slave connects to a master that has
TXNS transactions of five nodes and four edges in its log, and has them all
(transactions/s).  SLAVE-LIVE: the master commits LIVE transactions of
three updates and two creates while the slave is connected, and the slave
has them all.  Each ends when the slave sees a marker node committed last;
its node count is then checked."
  (let ((txns (scale 2000))
        (per 5)
        (live (scale 2000))
        (port (%rb-port)))
    (with-temp-directory (work)
      (let ((master (make-graph *perf-graph-name*
                                (namestring
                                 (ensure-directories-exist
                                  (merge-pathnames "master/" work)))
                                :master-p t
                                :replication-port port
                                :replication-key *rb-key*
                                :buffer-pool-size 4000))
            (child nil))
        (unwind-protect
             (let* ((*graph* master)
                    (ids (%rb-insert-chains txns per)))
               (%rb-write work "marker-1.sexp" (%rb-marker "m1"))
               (setf child
                     (%rb-spawn work :slave
                                (list :port port
                                      :dir (namestring
                                            (merge-pathnames "slave/"
                                                             work)))))
               (%rb-await work "loaded.sexp" :process child)
               (timed-ops ("slave-catchup" txns)
                 (%rb-write work "go.sexp")
                 (%rb-await work "done-1.sexp" :process child))
               (timed-ops ("slave-live" live)
                 (%rb-mixed-commits live ids)
                 (%rb-write work "marker-2.sexp" (%rb-marker "m2"))
                 (%rb-await work "done-2.sexp" :process child))
               (let ((count (%rb-await work "count.sexp" :process child))
                     (expected (+ (* txns per) 1 (* 2 live) 1)))
                 (assert (= expected count) ()
                         "slave: expected ~D p-nodes, got ~D"
                         expected count)))
          (%rb-finish work child)
          (ignore-errors (close-graph master :snapshot-p nil))
          (collect-garbage))))))

(defun %rb-slave (work config)
  "The slave's end of BENCH-SLAVE-REPLICATION."
  (%rb-write work "loaded.sexp")
  (%rb-await work "go.sexp")
  (let ((g (make-graph *perf-graph-name*
                       (namestring
                        (ensure-directories-exist (getf config :dir)))
                       :slave-p t
                       :master-host "localhost"
                       :replication-port (getf config :port)
                       :replication-key *rb-key*
                       :buffer-pool-size 4000)))
    (unwind-protect
         (let ((*graph* g))
           (dolist (n '(1 2))
             (let ((marker (%rb-await work (format nil "marker-~D.sexp" n))))
               (%rb-poll (lambda () (lookup-vertex marker :graph g))
                         (format nil "marker ~D" n))
               (%rb-write work (format nil "done-~D.sexp" n))))
           (%rb-write work "count.sexp" (count-vertices g))
           (%rb-await work "close.sexp"))
      (ignore-errors (close-graph g :snapshot-p nil)))))

;;; ---------------------------------------------------------------------------
;;; A device syncing with its hub
;;; ---------------------------------------------------------------------------

(defun %rb-hub-step (hub step tenth)
  "Make the hub's change for the device's request STEP; return how many
nodes it changed.  Each step has a tenth of the vals of its own."
  (ecase step
    ;; Relabel [0, tenth): the device pulls the changes.
    (1 (%rb-edit (%rb-in-range hub 0 tenth) 'label (constantly "h")))
    ;; Withhold [tenth, 2 tenth): the device purges them.
    (2 (%rb-edit (%rb-in-range hub tenth (* 2 tenth))
                 'val (constantly -1)))
    ;; [3 tenth, 4 tenth), which the device has relabelled and not pushed:
    ;; the hub edits another field of each.
    (3 (%rb-edit (%rb-in-range hub (* 3 tenth) (* 4 tenth))
                 'val (lambda (node) (+ 100000 (slot-value node 'val)))))
    (t (error "No hub step ~D." step))))

(defun bench-peer-sync ()
  "A device in a child image syncing with its hub over a loopback socket,
with no merge policy: the default.  The corpus is BENCH-PEER-REPLICATION's,
of N children, and each cell has a tenth of their vals of its own.
PEER-SYNC-FIRST: the first sync (nodes/s).  PEER-SYNC-IDLE: a sync with
nothing to pull or push (syncs/s).  PEER-SYNC-CHANGED: the hub relabelled
some.  PEER-SYNC-PURGE: the hub withheld some.  PEER-PUSH-EDIT: the device
relabelled some, one transaction each.  PEER-PUSH-CONFLICT: the device
relabelled some, and the hub then changed their vals.  PEER-PUSH-NEW: the
device made some, each with its edge from the root.  The device times its
own PEER-SYNC calls; the hub's end is untimed."
  (let* ((n (scale 5000))
         (tenth (floor n 10))
         (withheld (loop for i below n count (zerop (mod i 10))))
         (disclosed (- n withheld))
         (port (%rb-port)))
    (with-temp-directory (work)
      (let ((hub (make-graph *perf-graph-name*
                             (namestring
                              (ensure-directories-exist
                               (merge-pathnames "hub/" work)))
                             :peer-role :hub
                             :replication-port port
                             :replication-key *rb-key*
                             :export-predicate #'%peer-disclosable-p
                             :buffer-pool-size 4000))
            (child nil))
        (unwind-protect
             (let* ((*graph* hub)
                    (root (%peer-build-corpus hub n 500)))
               (graph-db::register-peer-device hub
                                               :origin-id *peer-bench-origin*
                                               :roots (list (id root))
                                               :scope :main)
               (setf child
                     (%rb-spawn work :device
                                (list :port port
                                      :n n
                                      :disclosed disclosed
                                      :dir (namestring
                                            (merge-pathnames "device/"
                                                             work)))))
               (%rb-await work "loaded.sexp" :process child)
               (%rb-write work "go.sexp")
               (loop for step from 1 to 3
                     do (%rb-await work (format nil "req-~D.sexp" step)
                                   :process child)
                        (%rb-write work (format nil "ack-~D.sexp" step)
                                   (%rb-hub-step hub step tenth)))
               (dolist (cell (%rb-await work "result.sexp" :process child))
                 (destructuring-bind (label ops seconds) cell
                   (record-throughput label ops seconds)))
               ;; What the hub made of the pushes differs between the
               ;; engines compared (GH #565, #566), so it is printed; only
               ;; what both must do is asserted.
               (flet ((labelled-d (nodes)
                        (count "d" nodes :key (lambda (v)
                                                (slot-value v 'label))
                                         :test #'equal)))
                 (let ((kept (labelled-d (%rb-in-range hub (* 2 tenth)
                                                       (* 3 tenth))))
                       (both (labelled-d (%rb-in-range hub 100000 200000)))
                       (made (%rb-in-range hub 200000 300000)))
                   (format t "~&  the hub has ~D of the device's edits, ~
                              both fields of ~D conflicting nodes, ~
                              and ~D device nodes~%"
                           kept both (length made))
                   (assert (= tenth (length made)) ()
                           "peer-push-new: the hub has ~D of ~D"
                           (length made) tenth)
                   (assert (every (lambda (v)
                                    (incoming-edges v :graph hub
                                                      :edge-type 'p-knows))
                                  made)
                           () "peer-push-new: a device node has no edge"))))
          (%rb-finish work child)
          (ignore-errors (close-graph hub :snapshot-p nil))
          (collect-garbage))))))

(defun %rb-device (work config)
  "The device's end of BENCH-PEER-SYNC: each cell times one or more
PEER-SYNC calls.  Writes the cells as (label ops seconds) to result.sexp."
  (%rb-write work "loaded.sexp")
  (%rb-await work "go.sexp")
  (let* ((n (getf config :n))
         (tenth (floor n 10))
         (disclosed (getf config :disclosed))
         (g (make-graph *perf-graph-name*
                        (namestring
                         (ensure-directories-exist (getf config :dir)))
                        :peer-role :device
                        :origin-id *peer-bench-origin*
                        :peer-host "localhost"
                        :replication-port (getf config :port)
                        :replication-key *rb-key*
                        :buffer-pool-size 4000))
         (cells '()))
    (unwind-protect
         (let ((*graph* g))
           (flet ((cell (label ops thunk)
                    (let ((start (get-internal-real-time)))
                      (funcall thunk)
                      (push (list label ops
                                  (/ (- (get-internal-real-time) start)
                                     (float internal-time-units-per-second)))
                            cells)))
                  (hub (step)
                    (%rb-write work (format nil "req-~D.sexp" step))
                    (%rb-await work (format nil "ack-~D.sexp" step)))
                  (sync ()
                    (graph-db::peer-sync g)))
             (cell "peer-sync-first" (+ 1 disclosed disclosed) #'sync)
             (let ((vertices (count-vertices g))
                   (edges (count-edges g)))
               (assert (and (= (1+ disclosed) vertices) (= disclosed edges))
                       () "first sync: ~D vertices and ~D edges, not ~D, ~D"
                       vertices edges (1+ disclosed) disclosed))
             (sync)
             (cell "peer-sync-idle" 20 (lambda () (dotimes (i 20) (sync))))
             (let ((changed (hub 1)))
               (cell "peer-sync-changed" changed #'sync)
               (let ((got (count "h" (%rb-in-range g 0 tenth)
                                 :key (lambda (v) (slot-value v 'label))
                                 :test #'equal)))
                 (assert (= changed got) ()
                         "changed: ~D of ~D relabelled" got changed)))
             (let ((before (count-vertices g))
                   (withheld (hub 2)))
               (cell "peer-sync-purge" withheld #'sync)
               (assert (= (- before withheld) (count-vertices g)) ()
                       "purge: ~D p-nodes left of ~D, ~D withheld"
                       (count-vertices g) before withheld))
             (let ((edits (%rb-edit (%rb-in-range g (* 2 tenth) (* 3 tenth))
                                    'label (constantly "d") :batch 1)))
               (cell "peer-push-edit" edits #'sync))
             ;; Untimed: the hub's re-homing of a push is pulled back by
             ;; the next sync, which is not the next cell's to time.
             (sync)
             (let ((edits (%rb-edit (%rb-in-range g (* 3 tenth) (* 4 tenth))
                                    'label (constantly "d") :batch 1)))
               (hub 3)
               (cell "peer-push-conflict" edits #'sync))
             (sync)
             (let ((root (first (%rb-in-range g 0 1))))
               (dotimes (k tenth)
                 (with-transaction ()
                   (make-p-knows :from root
                                 :to (make-p-node :val (+ 200000 k)
                                                  :label "new"))))
               (cell "peer-push-new" tenth #'sync)))
           (%rb-write work "result.sexp" (reverse cells))
           (%rb-await work "close.sexp"))
      (ignore-errors (close-graph g :snapshot-p nil)))))

;;; ---------------------------------------------------------------------------
;;; Walking a view, and rebuilding one
;;; ---------------------------------------------------------------------------

(defparameter *rb-labels*
  (coerce (loop for i below 100 collect (format nil "l~D" i)) 'vector))

(defun %rb-insert-labelled (n batch &key (offset 0))
  "N p-nodes, of VAL from OFFSET up and one of a hundred labels."
  (let ((i 0))
    (loop while (< i n)
          do (with-transaction ()
               (dotimes (k (min batch (- n i)))
                 (let ((v (+ offset i)))
                   (make-p-node :val v :label (aref *rb-labels* (mod v 100))))
                 (incf i))))))

(defun %rb-define-walk-views ()
  "The perf view, and a map-reduce view of the vals summed by label."
  (define-perf-views)
  (def-view p-node-sum-by-label :lessp (p-node :graph-db-perf-test)
    (:map (lambda (n)
            (when (slot-value n 'val)
              (yield (slot-value n 'label) (slot-value n 'val)))))
    (:reduce (lambda (keys values)
               (declare (ignore keys))
               (reduce #'+ values)))))

(defun %rb-ignore (key id value)
  (declare (ignore key id value)))

(defparameter *rb-cell-seconds* 1.0
  "A repeated cell runs at least this long: the real-time clock steps by a
millisecond, and an early exit cost less than one before GH #568.")

(defparameter *rb-walker-seconds* 30
  "How long VIEW-COMMIT-1-WHILE-WALKING's walker walks at most.  Before
GH #568 its first commit waited until the walker stopped (GH #575).")

(defun %rb-repeat (label min-ops fn)
  "Call FN with the call's index MIN-OPS times, and then until
*RB-CELL-SECONDS* have passed; record the calls/s.  Returns the calls."
  (let ((start (get-internal-real-time))
        (limit (* *rb-cell-seconds* internal-time-units-per-second))
        (ops 0))
    (loop do (funcall fn ops)
             (incf ops)
          until (and (>= ops min-ops)
                     (>= (- (get-internal-real-time) start) limit)))
    (record-throughput label ops
                       (/ (- (get-internal-real-time) start)
                          (float internal-time-units-per-second)))
    ops))

(defun %rb-commit-one (v)
  "A transaction of one p-node of VAL V."
  (with-transaction ()
    (make-p-node :val v :label (aref *rb-labels* (mod v 100)))))

(defun %rb-commits-while-walking (g n commits)
  "COMMITS one-node transactions, alone and then while another thread
walks the view over and over.  A commit takes the view's lock node by node,
and does not wait in its queue (GH #575)."
  (timed-ops ("view-commit-1" commits)
    (dotimes (i commits)
      (%rb-commit-one (+ n i))))
  (let* ((stop nil)
         (walks 0)
         (deadline nil)
         (walker (bt:make-thread
                  (lambda ()
                    (let ((*graph* g))
                      (loop until (or stop
                                      (and deadline
                                           (> (get-internal-real-time)
                                              deadline)))
                            do (map-view #'%rb-ignore 'p-node 'p-node-by-val
                                         :graph g)
                               (incf walks))))
                  :name "perf-view-walker")))
    (unwind-protect
         (progn
           (%rb-poll (lambda () (plusp walks)) "the first walk")
           (let ((before walks)
                 (start (get-internal-real-time))
                 (done 0))
             (setf deadline (+ start (* *rb-walker-seconds*
                                        internal-time-units-per-second)))
             (loop while (and (< done commits)
                              (< (get-internal-real-time) deadline))
                   do (%rb-commit-one (+ n commits done))
                      (incf done))
             (let ((walked (- walks before))
                   (elapsed (/ (- (get-internal-real-time) start)
                               (float internal-time-units-per-second))))
               (record-throughput "view-commit-1-while-walking" done
                                  elapsed)
               (record-throughput "view-walks-while-committing" walked
                                  elapsed))))
      (setf stop t)
      (bt:join-thread walker))))

(defun bench-view-walk ()
  "View walks and rebuilds over N p-nodes, with the perf view and a
map-reduce view (GH #568).  VIEW-INSERT-2-VIEWS: the inserts that fill them
(nodes/s).  VIEW-WALK-FULL: MAP-VIEW over every entry (entries/s).
VIEW-WALK-RANGE-1PCT, VIEW-WALK-EXIT-10 (leaving the function after ten
entries) and VIEW-WALK-COUNT-10 (:COUNT 10): walks/s.  REDUCED-VIEW-WALK:
MAP-REDUCED-VIEW over the hundred groups (walks/s).  VIEW-REGENERATE-MAP
and -REDUCE: REGENERATE-VIEW (nodes/s).  VIEW-COMMIT-1: one-node commits
(commits/s); VIEW-COMMIT-1-WHILE-WALKING: the same while a second thread
walks the view, and VIEW-WALKS-WHILE-COMMITTING its walks."
  (let ((n (scale 50000))
        (specs (gethash *perf-graph-name*
                        graph-db::*schema-view-metadata*)))
    (unwind-protect
         (with-perf-graph (g)
           (%rb-define-walk-views)
           (timed-ops ("view-insert-2-views" n)
             (%rb-insert-labelled n 1000))
           (let ((walks 5)
                 (seen 0))
             (timed-ops ("view-walk-full" (* walks n))
               (dotimes (i walks)
                 (map-view (lambda (key id value)
                             (declare (ignore key id value))
                             (incf seen))
                           'p-node 'p-node-by-val)))
             (assert (= seen (* walks n)) ()
                     "view-walk-full: ~D entries, not ~D" seen (* walks n)))
           (let* ((width (floor n 100))
                  (seen 0)
                  (walks (%rb-repeat
                          "view-walk-range-1pct" 10
                          (lambda (i)
                            (let ((start (mod (* i 97) (- n width))))
                              (map-view (lambda (key id value)
                                          (declare (ignore key id value))
                                          (incf seen))
                                        'p-node 'p-node-by-val
                                        :start-key start
                                        :end-key (+ start width -1)))))))
             (assert (<= (* walks (1- width)) seen (* walks (1+ width))) ()
                     "view-walk-range-1pct: ~D entries in ~D walks"
                     seen walks))
           (%rb-repeat "view-walk-exit-10" 10
                       (lambda (i)
                         (declare (ignore i))
                         (let ((k 0))
                           (block walk
                             (map-view (lambda (key id value)
                                         (declare (ignore key id value))
                                         (when (= (incf k) 10)
                                           (return-from walk)))
                                       'p-node 'p-node-by-val)))))
           (%rb-repeat "view-walk-count-10" 10
                       (lambda (i)
                         (declare (ignore i))
                         (map-view #'%rb-ignore 'p-node 'p-node-by-val
                                   :count 10)))
           (let ((groups (length (graph-db::map-reduced-view
                                  #'%rb-ignore 'p-node 'p-node-sum-by-label
                                  :collect-p t))))
             (assert (= 100 groups) ()
                     "reduced-view-walk: ~D groups, not 100" groups)
             (%rb-repeat "reduced-view-walk" 10
                         (lambda (i)
                           (declare (ignore i))
                           (graph-db::map-reduced-view
                            #'%rb-ignore 'p-node 'p-node-sum-by-label))))
           (timed-ops ("view-regenerate-map" n)
             (graph-db::regenerate-view g 'p-node 'p-node-by-val))
           (timed-ops ("view-regenerate-reduce" n)
             (graph-db::regenerate-view g 'p-node 'p-node-sum-by-label))
           (%rb-commits-while-walking g n (scale 200 20)))
      ;; The view registry is the image's: later perf graphs share the name.
      (setf (gethash *perf-graph-name* graph-db::*schema-view-metadata*)
            specs))))

;;; ---------------------------------------------------------------------------
;;; Entry point
;;; ---------------------------------------------------------------------------

(defparameter *replication-benches*
  '(bench-slave-replication bench-peer-sync bench-view-walk))

(defun run-replication-bench (&key (scale *perf-scale*) (tag "replication")
                                (output (report-pathname tag))
                                (only *replication-benches*) also)
  "The GH #574 benches ONLY, then the bench functions ALSO, in one report
at OUTPUT.  Unlike RUN-PERF-ONLY, the system directory is set, not bound,
for the replication threads, and set back at the end.  Leaves log4cl at
:ERROR, as both ends run.  Returns T."
  (let ((*perf-scale* scale)
        (saved (list graph-db::*system-directory*
                     graph-db::*type-registry*
                     graph-db::*system-clock*)))
    (reset-perf-report)
    (format t "~&=== graph-db replication bench (~A, scale ~A) ===~%"
            *lisp-impl* scale)
    (finish-output)
    (unwind-protect
         (with-gate-tripwire-off
           (%rb-globals (make-temp-directory))
           (dolist (bench (append only also))
             (funcall bench))
           (write-perf-report output :tag tag)
           (format t "~&Report: ~A~%" (namestring output)))
      (destructuring-bind (directory registry clock) saved
        (setf graph-db::*system-directory* directory
              graph-db::*type-registry* registry
              graph-db::*system-clock* clock))
      (graph-db-test-scratch:cleanup-scratch-run)))
  t)
