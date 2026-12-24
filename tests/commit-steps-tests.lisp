;;;; tests/commit-steps-tests.lisp -- something goes wrong at one step of
;;;; a commit after another, and then every way to read must give all of
;;;; the transaction or nothing, at once and after an open (GH #10029).
;;;; docs/superpowers/specs/2026-12-24-atomic-commit-design.md, sec. 10.

(in-package #:graph-db/test)

(def-suite commit-steps-suite
  :description "A fault before each step of a commit."
  :in graph-db-suite)

(in-suite commit-steps-suite)

(def-vertex cs-item ()
  ((tag :type string :unique t)
   (size :type integer :index t)
   (spot :type graph-db:geometry :index t)
   (vec :vector-index t)
   (label :type string))
  :cs-graph)

(def-edge cs-link () () :cs-graph)

(def-count-index cs-item (label) :cs-graph :name cs-labels)

;;; --- One transaction, and what it changes ---------------------------------

(defun %cs-new (tag size)
  (make-cs-item :tag tag :size size :label tag
                :spot (graph-db:make-point (float size 1d0) 50d0)
                :vec (coerce (list (float size 1.0) 1.0)
                             '(simple-array single-float (*)))))

(defun %cs-find (tag) (unique-lookup *graph* 'cs-item 'tag tag))

(defun %cs-fill ()
  "The view and three items, a linked to b, in the new store *GRAPH*."
  (def-view cs-by-label :lessp (cs-item :cs-graph)
    (:map (lambda (n) (yield (slot-value n 'label) (slot-value n 'size))))
    (:reduce (lambda (keys values)
               (declare (ignore keys))
               (reduce #'+ values))))
  (with-transaction ()
    (let ((a (%cs-new "a" 1)) (b (%cs-new "b" 2)))
      (%cs-new "c" 3)
      (make-cs-link :from a :to b))))

(defun %cs-commit ()
  "A create, an update, a delete and an edge, in one transaction."
  (with-transaction ()
    (let ((d (%cs-new "d" 4)) (b (copy (%cs-find "b"))))
      (setf (slot-value b 'size) 7
            (slot-value b 'label) "bb")
      (save b)
      (make-cs-link :from d :to b)
      (mark-deleted (%cs-find "c")))))

(defun %cs-tags (nodes)
  (sort (mapcar (lambda (n) (slot-value n 'tag)) nodes) #'string<))

(defun %cs-rows (rows)
  (mapcar (lambda (r) (list (cdr (assoc :key r)) (cdr (assoc :value r))))
          rows))

(defun %cs-state (g)
  "What each way to read G gives, a plist.  A read that signals gives the
condition's type."
  (let ((*graph* g) (state '()))
    (macrolet ((way (name form)
                 `(progn (push ,name state)
                         (push (handler-case ,form
                                 (error (c) (type-of c)))
                               state))))
      (way :scan (sort (map-vertices (lambda (n)
                                       (list (slot-value n 'tag)
                                             (slot-value n 'size)
                                             (slot-value n 'label)))
                                     g :collect-p t :vertex-type 'cs-item)
                       #'string< :key #'first))
      (way :edges (sort (map-edges
                         (lambda (e)
                           (format nil "~A-~A"
                                   (slot-value (lookup-vertex (from e)) 'tag)
                                   (slot-value (lookup-vertex (to e)) 'tag)))
                         g :collect-p t :edge-type 'cs-link)
                        #'string<))
      (way :unique (loop for tag in '("a" "b" "c" "d")
                         for n = (%cs-find tag)
                         collect (and n (slot-value n 'size))))
      (way :index (loop for size from 1 to 8
                        collect (%cs-tags (index-lookup g 'cs-item 'size
                                                        size))))
      (way :range (%cs-tags (index-range g 'cs-item 'size)))
      (way :rows (map-view (lambda (key id value)
                             (declare (ignore id))
                             (list key value))
                           'cs-item 'cs-by-label :graph g :collect-p t))
      (way :totals (%cs-rows (invoke-graph-view 'cs-item 'cs-by-label
                                                :graph g :group-p t)))
      (way :total (%cs-rows (list (invoke-graph-view 'cs-item 'cs-by-label
                                                     :graph g))))
      (way :near (%cs-tags (mapcar #'car
                                   (find-nodes-near 'cs-item 50d0 2.5d0
                                                    1000000 :graph g))))
      (way :vectors (%cs-tags
                     (mapcar (lambda (hit) (lookup-vertex (cdr hit)))
                             (vector-search
                              g 'cs-item 'vec
                              (coerce '(1.0 1.0)
                                      '(simple-array single-float (*)))
                              10))))
      (way :counts (loop for label in '("a" "b" "bb" "c" "d")
                         collect (count-index-lookup g 'cs-item '(label)
                                                     label))))
    (nreverse state)))

;;; --- The ways into the apply ----------------------------------------------

(defvar *cs-origin* (id16 7) "The author of what a device pulls.")

(defun %cs-peer-p (role) (member role '(:peer :pull)))

(defun %cs-make (role path)
  "A new store for ROLE at PATH, filled."
  (let* ((g (cond ((eq role :memory)
                   (graph-db::make-memory-graph :cs-graph path))
                  ((%cs-peer-p role)
                   (make-graph :cs-graph path :buffer-pool-size 1000
                               :peer-role :device :origin-id (id16 3)
                               :peer-host "localhost" :replication-port 0))
                  (t (make-graph :cs-graph path :buffer-pool-size 1000))))
         (*graph* g))
    (%cs-fill)
    g))

(defun %cs-open (role path)
  (cond ((eq role :memory) (graph-db::open-memory-graph :cs-graph path))
        ((%cs-peer-p role)
         (open-graph :cs-graph path :buffer-pool-size 1000
                                    :if-not-closed :recover
                                    :peer-role :device :origin-id (id16 3)
                                    :peer-host "localhost"
                                    :replication-port 0))
        (t (open-graph :cs-graph path :buffer-pool-size 1000
                                      :if-not-closed :recover))))

(defun %cs-close (g)
  (let ((*graph* g)) (close-graph g :snapshot-p nil)))

(defun %cs-log-file (g)
  "The log file of %CS-COMMIT on G, which is refused: => its octets and
its place."
  (let ((octets nil) (place nil) (*graph* g))
    (%af-call-swapping
     'graph-db::%posix-rename
     (lambda (old)
       (lambda (from to)
         (cond ((search ".txn" (namestring to))
                (setf octets (%rl-octets from) place to)
                (error "refused"))
               (t (funcall old from to)))))
     (lambda () (ignore-errors (%cs-commit))))
    (values octets place)))

(defun %cs-write-file (octets place)
  (with-open-file (out place :direction :output
                             :element-type '(unsigned-byte 8))
    (write-sequence octets out)))

(defun %cs-receive (g)
  "Apply %CS-COMMIT to the slave G as FOLLOW-MASTER does what it reads."
  (multiple-value-bind (octets place) (%cs-log-file g)
    (%cs-write-file octets place)
    (let ((file (graph-db::load-tx-file place)))
      (graph-db::apply-transaction-file
       (lambda ()
         (graph-db::apply-replicated-transaction
          (make-instance 'graph-db::replicated-transaction
                         :graph g
                         :transaction-id (graph-db::transaction-id file)
                         :writes (graph-db::writes file))
          g))
       place
       (graph-db::%posix-reopen place graph-db::+o-wronly+)
       (graph-db::transaction-manager g)))))

(defun %cs-pull (g)
  "Apply %CS-COMMIT to the device G as an op of another's."
  (multiple-value-bind (octets place) (%cs-log-file g)
    (%cs-write-file octets place)
    (let ((file (graph-db::load-tx-file place)))
      (delete-file place)
      (graph-db::apply-peer-authored-op
       g (graph-db::make-peer-op
          :kind :authored :op-id (graph-db::gen-op-id) :origin *cs-origin*
          :lamport 9 :tx-id (graph-db::transaction-id file)
          :writes (graph-db::writes file))))))

(defun %cs-replay (g role path)
  "Close G, put the log file of %CS-COMMIT where a kill leaves it, and
open the store, which applies it.  => the open store."
  (multiple-value-bind (octets place) (%cs-log-file g)
    (%cs-close g)
    (%cs-write-file octets place)
    (%cs-open role path)))

;;; --- The fault ------------------------------------------------------------

(define-condition cs-time-limit (error) ())
(define-condition cs-error (error) ())
(define-condition cs-warning (warning) ())

(defun %cs-from-outside (send)
  "Have another thread call SEND on this one, and wait until it has: an
interrupt a thread sends itself comes at once on some Lisps, held off or
not."
  (let ((me (bt:current-thread)) (sent (bt:make-semaphore)))
    (bt:make-thread (lambda ()
                      (funcall send me)
                      (bt:signal-semaphore sent))
                    :name "commit-steps fault")
    (bt:wait-on-semaphore sent :timeout 30)))

(defun %cs-fault (fault)
  (ecase fault
    (:none)
    (:error (error 'cs-error))
    (:warning (warn 'cs-warning))
    (:limit (%cs-from-outside
             (lambda (thread)
               (bt:interrupt-thread
                thread (lambda () (error 'cs-time-limit))))))
    (:thread-end (%cs-from-outside #'bt:destroy-thread))))

(defun %cs-outcome (thunk)
  "Call THUNK in a thread of its own.  => how it ended, and its value."
  (let* ((outcome :thread-ended) (value nil) (graph *graph*)
         (system graph-db::*system-directory*)
         (thread (bt:make-thread
                  (lambda ()
                    (let ((*graph* graph) (graph-db::*system-directory* system))
                      (setf outcome
                            (handler-case (progn (setf value (funcall thunk))
                                                 :ok)
                              (cs-error () :error)
                              (cs-warning () :warning)
                              (cs-time-limit () :limit)
                              (error (c) (type-of c))))))
                  :name "commit-steps")))
    (ignore-errors (bt:join-thread thread))
    (values outcome value)))

(defparameter *cs-steps*
  '((graph-db::prepare-count-pass 1)
    (graph-db::apply-tx-write 1)
    (graph-db::add-node-to-indexes 1)
    (graph-db::lhash-insert 1)
    (graph-db::finalize-node 1)
    (graph-db::apply-tx-write 2)
    (graph-db::archive-node-version 1)
    (graph-db::lhash-update 1)
    (graph-db::apply-tx-write 4)
    (graph-db::apply-tx-write-to-views 1)
    (graph-db::add-to-views 1)
    (graph-db::update-in-views 1)
    (graph-db::apply-tx-write-to-views 4)
    (graph-db::apply-tx-write-to-spatial-index 1)
    (graph-db::apply-tx-write-to-spatial-index 3)
    (graph-db::apply-tx-write-to-vector-segments 1)
    (graph-db::apply-tx-write-to-vector-segments 3)
    (graph-db::apply-tx-write-to-unique-indexes 1)
    (graph-db::apply-tx-write-to-unique-indexes 3)
    (graph-db::apply-tx-write-to-secondary-indexes 1)
    (graph-db::apply-tx-write-to-secondary-indexes 3)
    (graph-db::finish-count-pass 1)
    (graph-db::reap-old-versions 1)
    (graph-db::persist-highest-transaction-id 1)
    (graph-db::%flag-transaction-file 1))
  "The steps of an apply and of what surrounds it, in their order: a
function, and which call of it the fault comes before.")

(defun %cs-run (role fault step)
  "Make a store for ROLE and commit to it, or what ROLE does instead,
with FAULT before STEP, or no STEP.  => how it ended; what the store reads
as then, NIL when the open was left; what after a close and an open; and
what before all of it."
  (with-temp-directory (dir)
    (let* ((path (namestring dir)) (g (%cs-make role path)) (*graph* g)
           (before (%cs-state g)) (calls 0) (reached (null step)))
      (flet ((work ()
               (ecase role
                 ((:commit :memory :peer) (%cs-commit) g)
                 (:slave (%cs-receive g) g)
                 (:pull (%cs-pull g) g)
                 (:replay (setf g (%cs-replay (shiftf g nil) role path))))))
        (multiple-value-bind (outcome)
            (if (null step)
                (%cs-outcome #'work)
                (%af-call-swapping
                 (first step)
                 (lambda (old)
                   (lambda (&rest arguments)
                     (when (= (incf calls) (second step))
                       (setf reached t)
                       (%cs-fault fault))
                     (apply old arguments)))
                 (lambda () (%cs-outcome #'work))))
          (let ((now (when g (prog1 (%cs-state g) (%cs-close g)))))
            (let* ((g (%cs-open role path))
                   (then (prog1 (%cs-state g) (%cs-close g))))
              (values (if reached outcome :not-reached)
                      now then before))))))))

(defun %cs-broken (fault &key (steps *cs-steps*) (role :commit))
  "The STEPS after which a store is not whole when FAULT came before them,
each (STEP OUTCOME NOW THEN).  FAULT is :NONE, :ERROR, :WARNING, :LIMIT or
:THREAD-END.  Whole: all of the transaction or nothing, at once and after
an open; nothing when the caller got an error, all when it got none."
  (multiple-value-bind (outcome now after before) (%cs-run role :none nil)
    (declare (ignore now))
    (assert (eq :ok outcome) () "Without a fault: ~A" outcome)
    (assert (not (equal before after)))
    (flet ((name (state)
             (cond ((null state) nil)
                   ((equal state before) :before)
                   ((equal state after) :after)
                   (t (list :part (loop for (way read) on state by #'cddr
                                        unless (equal read (getf after way))
                                          collect way))))))
      (loop for step in steps
            for i from 1
            for (outcome now then)
              = (multiple-value-list (%cs-run role fault step))
            do (when (zerop (mod i 5)) (collect-garbage))
            unless (and (or (null now) (equal now then))
                        (member (name then)
                                (case outcome
                                  (:ok '(:after))
                                  (:error '(:before))
                                  ((:limit :warning :thread-ended)
                                   '(:before :after)))))
              collect (list step outcome (name now) (name then))))))

;;; --- What is known to be broken -------------------------------------------

(defparameter *cs-broken-by-an-error* (butlast *cs-steps*)
  "The last is the mark, and a commit does without it.")

(test a-commit-that-nothing-stops-is-whole
  (is (null (%cs-broken :none :steps '((graph-db::prepare-count-pass 1))))))

(test an-error-in-the-writing-still-breaks-these-steps
  "What GH #10043 to #10045 are to mend.  A step that is mended fails here
until it is taken off the list."
  (is (equal *cs-broken-by-an-error*
             (mapcar #'first (%cs-broken :error)))))
