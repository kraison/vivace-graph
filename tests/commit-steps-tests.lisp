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

(defun %cs-view ()
  (def-view cs-by-label :lessp (cs-item :cs-graph)
    (:map (lambda (n) (yield (slot-value n 'label) (slot-value n 'size))))
    (:reduce (lambda (keys values)
               (declare (ignore keys))
               (reduce #'+ values)))))

(defun %cs-fill ()
  "The view and three items, a linked to b, in the new store *GRAPH*."
  (%cs-view)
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

;; :FILES is a device of the files' engine, with a .txn file for each
;; commit (GRAPH-DB::*COMMITS-TO-FILES-P*); a :PEER has a commit log
;; since GH #10078.
(defun %cs-peer-p (role) (member role '(:peer :pull :ship :purge :files)))

(defvar *cs-level* nil
  "The level of a store that %CS-MAKE and %CS-OPEN make or open without
a role of its own; NIL: the default (GH #10077).")

(defun %cs-level-args ()
  (and *cs-level* (list :durability *cs-level*)))

(defun %cs-role-args (role)
  "What MAKE-GRAPH and OPEN-GRAPH take for ROLE beside the store.  A
:SLAVE's master is nowhere: its thread tries, and the test is its
master (%CS-RECEIVE)."
  (append
   (cond ((%cs-peer-p role)
          (list :peer-role :device :origin-id (id16 3)
                :peer-host "localhost" :replication-port 0))
         ((eq role :hub)
          (list :peer-role :hub :origin-id (id16 3)
                :replication-port 0 :replication-key "k"))
         ((eq role :master)
          (list :master-p t :replication-port 0 :replication-key "k"))
         ((eq role :slave)
          (list :slave-p t :master-host "127.0.0.1" :replication-port 1
                :replication-key "k")))
   (%cs-level-args)))

;; A memory graph, and a memory hub and device: on the commit log since
;; GH #10079.
(defun %cs-memory-p (role)
  (member role '(:memory :memory-hub :memory-device)))

(defun %cs-memory-args (role)
  (append (ecase role
            (:memory '())
            (:memory-hub (%cs-role-args :hub))
            (:memory-device (%cs-role-args :peer)))
          (and (eq role :memory) (%cs-level-args))))

(defun %cs-make (role path)
  "A new store for ROLE at PATH, filled."
  (let* ((g (if (%cs-memory-p role)
                (apply #'graph-db::make-memory-graph :cs-graph path
                       (%cs-memory-args role))
                (let ((graph-db::*commits-to-files-p* (eq role :files)))
                  (apply #'make-graph :cs-graph path
                         :buffer-pool-size 1000 (%cs-role-args role)))))
         (*graph* g))
    (%cs-fill)
    g))

(defun %cs-open (role path)
  (if (%cs-memory-p role)
      (apply #'graph-db::open-memory-graph :cs-graph path
             (%cs-memory-args role))
      (let ((graph-db::*commits-to-files-p* (eq role :files)))
        (apply #'open-graph :cs-graph path :buffer-pool-size 1000
               :if-not-closed :recover (%cs-role-args role)))))

(defun %cs-close (g)
  (let ((*graph* g)) (close-graph g :snapshot-p nil)))

(defun %cs-log-file (g)
  "The log file of %CS-COMMIT on G, which is refused: => its octets and
its place.  Of a store with a commit log: what its file would be, the
id in its header, and where; the third value is that id."
  (let ((octets nil) (place nil) (id nil) (*graph* g))
    (if (graph-db::commit-log g)
        (%af-call-swapping
         'graph-db::commit-log-append
         (lambda (old)
           (declare (ignore old))
           (lambda (log record-id body crc &rest keys)
             (declare (ignore log crc keys))
             (setf octets (copy-seq body)
                   id record-id
                   place (make-pathname
                          :name (format nil "~16,'0X" id) :type "txn"
                          :defaults
                          (graph-db::persistent-transaction-directory g)))
             (graph-db::serialize-uint64
              octets id graph-db::+tx-header-id-offset+)
             (error 'graph-db:log-append-error :cause "refused")))
         (lambda () (ignore-errors (%cs-commit))))
        (%af-call-swapping
         'graph-db::%posix-rename
         (lambda (old)
           (lambda (from to)
             (cond ((search ".txn" (namestring to))
                    (setf octets (%rl-octets from) place to)
                    (error "refused"))
                   (t (funcall old from to)))))
         (lambda () (ignore-errors (%cs-commit)))))
    (values octets place id)))

(defun %cs-receive (g &optional (around #'funcall))
  "Apply %CS-COMMIT to the slave G as FOLLOW-MASTER does what it reads.
AROUND is called with a function that does the apply alone."
  (multiple-value-bind (octets place id) (%cs-log-file g)
    (declare (ignore place))
    (funcall around
             (lambda () (graph-db::apply-received-record g id octets)))))

(defun %cs-loaded (g)
  "%CS-COMMIT on G, which is refused, as its log file reads."
  (multiple-value-bind (octets place) (%cs-log-file g)
    (%rl-write-file octets place)
    (prog1 (graph-db::load-tx-file place)
      (delete-file place))))

(defun %cs-pull (g &optional (around #'funcall))
  "Apply %CS-COMMIT to the device G as an op of another's.  AROUND is
%CS-RECEIVE's."
  (let ((file (%cs-loaded g)))
    (funcall
     around
     (lambda ()
       (graph-db::apply-peer-authored-op
        g (graph-db::make-peer-op
           :kind :authored :op-id (graph-db::gen-op-id) :origin *cs-origin*
           :lamport 9 :tx-id (graph-db::transaction-id file)
           :writes (graph-db::writes file)))))))

(defun %cs-ship (g &optional (around #'funcall))
  "Apply what %CS-COMMIT writes to the device G as nodes a hub ships:
each a create, and none that is deleted.  AROUND is %CS-RECEIVE's."
  (let ((file (%cs-loaded g)))
    (funcall
     around
     (lambda ()
       (graph-db::apply-peer-create-writes
        g (graph-db::transaction-id file)
        (loop for write in (graph-db::writes file)
              unless (typep write 'graph-db::tx-delete)
                collect (make-instance 'graph-db::tx-create
                                       :node (graph-db::node write)))
        *cs-origin*)))))

(defun %cs-purge (g)
  "Purge an item and an edge from the device G, as its hub asks."
  (graph-db::apply-peer-purge
   g (cons (id (%cs-find "c"))
           (map-edges #'id g :collect-p t :edge-type 'cs-link))))

(defun %cs-replay (g role path)
  "Close G, put the log file of %CS-COMMIT, or its record in the commit
log, where a kill leaves it, and open the store, which applies it.  =>
the open store."
  (let ((log-p (graph-db::commit-log g))
        (directory (graph-db::persistent-transaction-directory g)))
    (multiple-value-bind (octets place id) (%cs-log-file g)
      (%cs-close g)
      (if log-p
          ;; The record's body has no id in its header.
          (let ((log (graph-db::open-commit-log directory))
                (body (copy-seq octets)))
            (graph-db::serialize-uint64
             body 0 graph-db::+tx-header-id-offset+)
            (graph-db::commit-log-append log id body
                                         (graph-db::crc32c body))
            (graph-db::close-commit-log log))
          (%rl-write-file octets place))
      (%cs-open role path))))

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
    (graph-db::store-view-plans 1)
    (graph-db::remove-from-skip-list 1)
    ;; The first row, the first key's total and the total over all keys.
    (graph-db::%set-view-entry 1)
    (graph-db::%set-view-entry 3)
    (graph-db::%set-view-entry 5)
    (graph-db::store-planned-steps 2)
    (graph-db::%store-spatial-entry 1)
    (graph-db::%drop-spatial-entry 1)
    (graph-db::apply-tx-write-to-vector-segments 1)
    (graph-db::apply-tx-write-to-vector-segments 3)
    (graph-db::store-planned-steps 3)
    (graph-db::uix-put 1)
    (graph-db::uix-remove 1)
    (graph-db::store-planned-steps 4)
    (graph-db::ix-put 1)
    (graph-db::ix-remove 1)
    (graph-db::finish-count-pass 1)
    (graph-db::persist-highest-transaction-id 1)
    (graph-db::reap-old-versions 1))
  "The steps of an apply, in their order: a function, and which call of
it the fault comes before.  The last but one is the mark that an open's
replay goes by (GH #10077); the old versions go after it.")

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
                 ((:commit :memory :memory-hub :memory-device :peer
                   :files :master :hub)
                  (%cs-commit) g)
                 (:slave (%cs-receive g) g)
                 (:pull (%cs-pull g) g)
                 (:ship (%cs-ship g) g)
                 (:purge (%cs-purge g) g)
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
  "Before the mark too: the commit is whole then, and the caller is told
of an error.  Not the last: old versions that cannot be removed are
logged, and the commit stands.")

(test a-commit-that-nothing-stops-is-whole
  (is (null (%cs-broken :none :steps '((graph-db::prepare-count-pass 1))))))

(test an-error-in-the-writing-still-breaks-these-steps
  "What GH #10043 to #10045 are to mend.  A step that is mended fails here
until it is taken off the list."
  (is (equal *cs-broken-by-an-error*
             (mapcar #'first (%cs-broken :error)))))

(test a-failed-removal-of-old-versions-leaves-the-commit
  "It is logged; the next change of the node removes them (GH #10043)."
  (is (null (%cs-broken :error
                        :steps '((graph-db::reap-old-versions 1))))))

;;; --- The log's own steps (GH #10077) ---------------------------------------

(test an-error-before-the-append-changes-nothing
  "The commit takes effect with the append of its record."
  (is (null (%cs-broken :error
                        :steps '((graph-db::commit-log-append 1))))))

(defun %cs-log-steps (level)
  "The append, the flush under the lock of a strict commit, and the wait
for the flush after the lock."
  (append '((graph-db::commit-log-append 1))
          (and (eq level :strict) '((graph-db::commit-log-flush 1)))
          '((graph-db::await-durable 1))))

(test the-log-s-steps-at-each-level
  "A limit and the end of the thread before each.  They are held off
from before the append, so the commit is whole each time, at once and
after an open."
  (dolist (level '(:strict :flushed :relaxed))
    (let* ((*cs-level* level)
           (after (nth-value 2 (%cs-run :commit :none nil))))
      (dolist (fault '(:limit :thread-end))
        (dolist (step (%cs-log-steps level))
          (multiple-value-bind (outcome now then)
              (%cs-run :commit fault step)
            (is (eq (if (eq fault :limit) :limit :thread-ended) outcome)
                "~A ~A ~A" level fault step)
            (is (equal after now) "~A ~A ~A" level fault step)
            (is (equal after then) "~A ~A ~A" level fault step)))))))

;;; --- What comes from outside waits ----------------------------------------

(defparameter *cs-few*
  '((graph-db::apply-tx-write 2)
    (graph-db::%set-view-entry 1)
    (graph-db::uix-put 1)
    (graph-db::persist-highest-transaction-id 1))
  "Steps for the ways in and the faults that need not go through all.")

;; A master, a slave, a hub and a device keep the commit log since GH
;; #10078; :FILES is a device of the files' engine.
(defparameter *cs-other-roles*
  '(:memory :memory-hub :memory-device :peer :files :master :hub :replay
    :slave :pull :ship :purge))

(defun %cs-few (role)
  "*CS-FEW*, or what ROLE does instead."
  (case role
    (:pull (append (butlast *cs-few*)
                   '((graph-db::persist-peer-pull-cursor 1)
                     (graph-db::record-applied-op 1))))
    (:purge '((graph-db::peer-purge-node 2)
              (graph-db::forget-peer-conflicts 1)))
    (t *cs-few*)))

(defmacro with-cs-store ((g before &optional (role :commit)) &body body)
  "BODY with G a new store for ROLE, *GRAPH* too, and BEFORE its state.
Every role's on disk has a commit log; :FILES' keeps a log file for each
commit."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let* ((,g (%cs-make ,role (namestring ,dir)))
              (*graph* ,g)
              (,before (%cs-state ,g)))
         (declare (ignorable ,before))
         (unwind-protect (progn ,@body)
           (%cs-close ,g))))))

(test held-off-work-is-finished-first
  (dolist (fault '(:limit :thread-end))
    (let ((done nil))
      (is (eq (if (eq :limit fault) :limit :thread-ended)
              (%cs-outcome (lambda ()
                             (graph-db::holding-off-interrupts
                               (%cs-fault fault)
                               (setf done t))
                             (sleep 1)))))
      (is-true done "~A" fault))))

#+sbcl
(test a-deadline-does-not-cut-held-off-work
  "A lock that is busy past the caller's deadline is waited for."
  (let* ((lock (bt:make-lock)) (held (bt:make-semaphore))
         (holder (bt:make-thread
                  (lambda ()
                    (bt:with-lock-held (lock)
                      (bt:signal-semaphore held)
                      (sleep 0.3))))))
    (bt:wait-on-semaphore held :timeout 30)
    (is (eq :had-it
            (handler-case
                (sb-sys:with-deadline (:seconds 0.05)
                  (graph-db::holding-off-interrupts
                    (bt:with-lock-held (lock) :had-it)))
              (sb-sys:deadline-timeout () :cut))))
    (bt:join-thread holder)))

(test a-time-limit-leaves-no-part-of-a-commit
  (is (null (%cs-broken :limit))))

(test the-end-of-its-thread-leaves-no-part-of-a-commit
  (is (null (%cs-broken :thread-end :steps *cs-few*))))

(test a-time-limit-leaves-no-part-in-the-other-ways-in
  (dolist (role *cs-other-roles*)
    (let ((broken (%cs-broken :limit :role role :steps (%cs-few role))))
      (is (null broken) "~A: ~S" role broken))))

;; Not on CCL: it runs a clean-up form, which a commit is in, with its
;; interrupts off, so there a limit comes after any commit.
#-ccl
(test a-limit-that-waits-for-the-lock-refuses-the-commit
  "Nothing is held off before the commit takes effect."
  (with-cs-store (g before)
    (let ((taken (bt:make-semaphore)) (let-go (bt:make-semaphore))
          (holder nil))
      (flet ((hold ()
               (graph-db::with-transaction-manager-lock
                   ((graph-db::transaction-manager g))
                 (bt:signal-semaphore taken)
                 (bt:wait-on-semaphore let-go :timeout 20))))
        ;; What a commit to a log does before the lock (GH #10077).
        (is (eq :limit
                (%af-call-swapping
                 'graph-db::assemble-tx-bytes
                 (lambda (old)
                   (lambda (tx)
                     (let ((me (bt:current-thread)))
                       (setf holder (bt:make-thread #'hold))
                       (bt:wait-on-semaphore taken :timeout 20)
                       (bt:make-thread
                        (lambda ()
                          (sleep 0.3)
                          (bt:interrupt-thread
                           me (lambda ()
                                (bt:signal-semaphore let-go)
                                (error 'cs-time-limit))))))
                     (funcall old tx)))
                 (lambda () (%cs-outcome #'%cs-commit)))))
        (bt:join-thread holder)
        (is (equal before (%cs-state g)))
        (is (null (%rl-files g "txn")))))))

(test a-commit-inside-held-off-code-commits
  "The caller's limit comes when the caller's code ends."
  (with-cs-store (g before)
    (let ((committed nil))
      (is (eq :limit (%cs-outcome
                      (lambda ()
                        (graph-db::holding-off-interrupts
                          (%cs-fault :limit)
                          (%cs-commit)
                          (setf committed t))
                        (sleep 1)))))
      (is-true committed)
      (is (equal '(1 7 nil 4) (getf (%cs-state g) :unique))))))

(test a-limit-in-the-clean-up-leaves-no-log-file
  "The clean-up of a device of the files' engine deletes its log file;
a store with a commit log waits there for its flush (GH #10077), a
device too (GH #10078)."
  (loop for (role step) in '((:files graph-db::discard-transaction-file)
                             (:commit graph-db::await-durable)
                             (:peer graph-db::await-durable))
        do (with-cs-store (g before role)
             (is (eq :limit
                     (%af-call-swapping
                      step
                      (lambda (old)
                        (lambda (&rest arguments)
                          (%cs-fault :limit)
                          (apply old arguments)))
                      (lambda () (%cs-outcome #'%cs-commit))))
                 "~A" role)
             (is (null (%rl-files g "txn")) "~A" role)
             (is (equal '(1 7 nil 4) (getf (%cs-state g) :unique))
                 "~A" role))))

(test a-transaction-says-whether-it-took-effect
  "NIL in its body and after a refusal, true after a limit that came late."
  (with-cs-store (g before)
    (let ((tx nil) (inside :unasked))
      (flet ((said-with (step fault)
               (%af-call-swapping
                step
                (lambda (old)
                  (lambda (&rest arguments)
                    (%cs-fault fault)
                    (apply old arguments)))
                (lambda ()
                  (%cs-outcome
                   (lambda ()
                     (with-transaction ()
                       (setf tx graph-db::*transaction*
                             inside (transaction-committed-p tx))
                       (%cs-new "e" 5))))))
               (transaction-committed-p tx)))
        (is-false (said-with 'graph-db::validate-live-heads :error))
        (is (null inside))
        (is-true (said-with 'graph-db::apply-tx-write :limit))
        (is (null inside))))))

;;; --- Warnings wait too ----------------------------------------------------

(test a-warning-leaves-no-part-of-a-commit
  (is (null (%cs-broken :warning))))

(test a-warning-leaves-no-part-in-the-other-ways-in
  (dolist (role *cs-other-roles*)
    (let ((broken (%cs-broken :warning :role role :steps (%cs-few role))))
      (is (null broken) "~A: ~S" role broken))))

(defun %cs-commit-with (name before-call)
  "%CS-COMMIT, with BEFORE-CALL called before each call of the engine's
NAME.  => the transaction that committed, as a hook gets it, or NIL; the
warnings heard, oldest first; and what each saw of the commit: whether the
hook had run, and whether another thread could have the manager lock."
  (let ((committed nil) (heard '()) (seen '())
        (tm (graph-db::transaction-manager *graph*)))
    (flet ((lock-free-p ()
             (let ((had-it (bt:make-semaphore)))
               (bt:make-thread
                (lambda ()
                  (graph-db::with-transaction-manager-lock (tm)
                    (bt:signal-semaphore had-it))))
               (and (bt:wait-on-semaphore had-it :timeout 2) t))))
      (let ((graph-db:*after-commit-hooks*
              (list (lambda (tx) (setf committed tx)))))
        (%af-call-swapping
         name
         (lambda (old)
           (lambda (&rest arguments)
             (funcall before-call)
             (apply old arguments)))
         (lambda ()
           (handler-bind ((cs-warning
                            (lambda (c)
                              (push c heard)
                              (push (list (and committed t) (lock-free-p))
                                    seen)
                              (when (find-restart 'muffle-warning c)
                                (muffle-warning c)))))
             (%cs-commit))))))
    (values committed (nreverse heard) (nreverse seen))))

(defun %cs-once (function)
  "A function that calls FUNCTION the first time only."
  (let ((calls 0))
    (lambda () (when (= 1 (incf calls)) (funcall function)))))

(test a-warning-is-heard-after-the-hooks
  "By then the commit is made, and the manager lock is free."
  (with-cs-store (g before)
    (multiple-value-bind (tx heard seen)
        (%cs-commit-with 'graph-db::apply-tx-write
                         (lambda () (warn 'cs-warning)))
      (is (= 4 (length heard)))
      (is (equal heard (graph-db::kept-warnings tx)))
      (is (every (lambda (s) (equal '(t t) s)) seen))
      (is (equal '(1 7 nil 4) (getf (%cs-state g) :unique))))))

(test a-refused-attempts-warnings-are-not-repeated
  (with-cs-store (g before)
    (let ((attempts 0))
      (multiple-value-bind (tx heard)
          (%cs-commit-with 'graph-db::validate-live-heads
                           (lambda ()
                             (warn 'cs-warning)
                             (when (= 1 (incf attempts))
                               (error 'graph-db::validation-conflict
                                      :transaction
                                      graph-db::*transaction*))))
        (is-true tx)
        (is (= 2 attempts))
        (is (= 1 (length heard)))))))

(test a-warning-without-a-restart-passes-by
  "SIGNAL makes none.  Kept, it could not be muffled where it came from."
  (with-cs-store (g before)
    (multiple-value-bind (tx heard seen)
        (%cs-commit-with 'graph-db::apply-tx-write
                         (%cs-once (lambda () (signal 'cs-warning))))
      (is-true tx)
      (is (= 1 (length heard)))
      (is (eq nil (first (first seen))) "at once")
      (is (null (graph-db::kept-warnings tx))))))

(test a-warning-that-a-view-handles-itself-is-not-kept
  (with-cs-store (g before)
    (multiple-value-bind (tx heard)
        (%cs-commit-with 'graph-db::%set-view-entry
                         (lambda ()
                           (handler-case (warn 'cs-warning)
                             (cs-warning () nil))))
      (is-true tx)
      (is (null heard))
      (is (null (graph-db::kept-warnings tx))))))

(define-condition cs-numbered (cs-warning)
  ((number :initarg :number :reader cs-number)))

(defun %cs-numbers-heard (role step)
  "ROLE's work, each call of STEP in it warning with the next number.  =>
the numbers a handler outside is given, in their order, and how many there
were."
  (with-temp-directory (dir)
    (let* ((path (namestring dir)) (g (%cs-make role path)) (*graph* g)
           (made 0) (heard '()))
      (handler-bind ((cs-numbered (lambda (c)
                                    (push (cs-number c) heard)
                                    (muffle-warning c))))
        (%af-call-swapping
         step
         (lambda (old)
           (lambda (&rest arguments)
             (warn 'cs-numbered :number (incf made))
             (apply old arguments)))
         (lambda ()
           (ecase role
             (:commit (%cs-commit))
             (:slave (%cs-receive g))
             (:pull (%cs-pull g))
             (:ship (%cs-ship g))
             (:purge (%cs-purge g))
             (:replay (setf g (%cs-replay g role path)))))))
      (%cs-close g)
      (values (nreverse heard) made))))

(test every-warning-is-heard-once-and-in-order
  (loop for (role step) in '((:commit graph-db::apply-tx-write)
                             (:slave graph-db::apply-tx-write)
                             (:pull graph-db::apply-tx-write)
                             (:ship graph-db::apply-tx-write)
                             (:purge graph-db::peer-purge-node)
                             (:replay graph-db::apply-tx-write))
        do (multiple-value-bind (heard made) (%cs-numbers-heard role step)
             (is (< 1 made) "~A" role)
             (is (equal (loop for i from 1 to made collect i) heard)
                 "~A" role))))

(test a-kept-warning-is-in-the-log-at-once
  "A handler may never hear of it: a late limit leaves before."
  (with-cs-store (g before)
    (let ((outcome nil))
      (is (search "CS-WARNING"
                  (string-upcase
                   (%ucp-logged
                    (lambda ()
                      (setf outcome
                            (%cs-outcome
                             (lambda ()
                               (%cs-commit-with
                                'graph-db::apply-tx-write
                                (%cs-once (lambda ()
                                            (warn 'cs-warning)
                                            (%cs-fault :limit))))))))))))
      (is (eq :limit outcome)))))

;;; --- The hooks after a late limit -----------------------------------------

(defun %cs-late-limit (step)
  "%CS-COMMIT with a hook, and a time limit before STEP, or none.  => how it
ended, whether the hook was called, and what was logged."
  (let ((called nil) (outcome nil))
    (let ((text (%ucp-logged
                 (lambda ()
                   (flet ((work ()
                            (setf outcome
                                  (%cs-outcome
                                   (lambda ()
                                     (let ((graph-db:*after-commit-hooks*
                                             (list (lambda (tx)
                                                     (declare (ignore tx))
                                                     (setf called t)))))
                                       (%cs-commit)))))))
                     (if step
                         (let ((fault (%cs-once
                                       (lambda () (%cs-fault :limit)))))
                           (%af-call-swapping
                            step
                            (lambda (old)
                              (lambda (&rest arguments)
                                (funcall fault)
                                (apply old arguments)))
                            #'work))
                         (work)))))))
      (values outcome called text))))

(test a-late-limit-skips-the-hooks-and-the-log-says-so
  "In the writing, and after it: while the log file of a device of the
files' engine is deleted, or a commit waits for its flush (GH #10077,
#10078)."
  (loop for (role step) in '((:commit graph-db::apply-tx-write)
                             (:commit graph-db::await-durable)
                             (:commit nil)
                             (:peer graph-db::apply-tx-write)
                             (:peer graph-db::await-durable)
                             (:peer nil)
                             (:files graph-db::apply-tx-write)
                             (:files graph-db::discard-transaction-file)
                             (:files nil))
        do (with-cs-store (g before role)
             (multiple-value-bind (outcome called text)
                 (%cs-late-limit step)
               (is (eq (if step :limit :ok) outcome) "~A ~A" role step)
               (is (eq (null step) called) "~A ~A" role step)
               (is (eq (null step) (null (search "hooks" text)))
                   "~A ~A: ~A" role step text))
             (is (not (equal before (%cs-state g))) "~A ~A" role step))))

(test the-log-says-hooks-are-skipped-only-when-they-are
  "Not of a transaction that did not take effect, nor where there are none."
  (with-cs-store (g before)
    (flet ((logged (hooks thunk)
             (search "hooks"
                     (%ucp-logged
                      (lambda ()
                        (let ((graph-db:*after-commit-hooks* hooks))
                          (ignore-errors (funcall thunk))))))))
      (is (null (logged '(identity)
                        (lambda () (with-transaction () (error 'cs-error))))))
      (is (null (logged '(identity)
                        (lambda ()
                          (with-transaction ()
                            (make-cs-item :tag "a" :size 1 :label "a"))))))
      (is (equal before (%cs-state g)) "a second \"a\" is refused")
      (is (null (logged '()
                        (lambda ()
                          (%af-call-swapping
                           'graph-db::cleanup-transaction
                           (constantly (lambda (tx)
                                         (declare (ignore tx))
                                         (error 'cs-error)))
                           #'%cs-commit)))))
      (is (not (equal before (%cs-state g))) "committed"))))

;;; --- The id file is open before the commit point --------------------------

(defun %cs-id-file-openings (role)
  "How often ROLE's work asks for the name of transaction-id.dat while it
writes the id."
  (with-temp-directory (dir)
    (let* ((path (namestring dir)) (g (%cs-make role path)) (*graph* g)
           (writing nil) (openings 0) (writings 0))
      (%af-call-swapping
       'graph-db::persist-highest-transaction-id
       (lambda (old)
         (lambda (&rest arguments)
           (setf writing t)
           (incf writings)
           (unwind-protect (apply old arguments)
             (setf writing nil))))
       (lambda ()
         (%af-call-swapping
          'graph-db::highest-transaction-id-file
          (lambda (old)
            (lambda (&rest arguments)
              (when writing (incf openings))
              (apply old arguments)))
          (lambda ()
            (ecase role
              ((:commit :memory) (%cs-commit))
              (:slave (%cs-receive g))
              (:ship (%cs-ship g))
              (:replay (setf g (%cs-replay g role path))))))))
      (%cs-close g)
      (assert (plusp writings))
      openings)))

(test the-id-file-is-not-opened-after-the-commit-point
  (dolist (role '(:commit :memory :slave :ship :replay))
    (is (= 0 (%cs-id-file-openings role)) "~A" role)))

(defun %cs-call-without-id-file (g thunk)
  "Call THUNK while the id file of G cannot be opened: there is a directory
in its place."
  (let* ((file (graph-db::highest-transaction-id-file g))
         (aside (make-pathname :type "aside" :defaults file))
         (place (uiop:ensure-directory-pathname (namestring file))))
    (rename-file file aside)
    (ensure-directories-exist place)
    (unwind-protect (funcall thunk)
      (uiop:delete-empty-directory place)
      (rename-file aside file))))

(test a-commit-that-cannot-open-its-id-file-changes-nothing
  (dolist (role '(:commit :slave :ship))
    (with-temp-directory (dir)
      (let* ((path (namestring dir)) (g (%cs-make role path)) (*graph* g)
             (before (%cs-state g))
             (outcome nil))
        (flet ((without (apply)
                 (setf outcome (%cs-call-without-id-file
                                g (lambda () (%cs-outcome apply))))))
          (ecase role
            (:commit (without #'%cs-commit))
            (:slave (%cs-receive g #'without))
            (:ship (%cs-ship g #'without))))
        ;; Of the system: SB-INT:SIMPLE-FILE-ERROR, or the engine's own.
        (is-false (member outcome '(nil :ok type-error)) "~A" role)
        (is (equal before (%cs-state g)) "~A" role)
        (when (eq role :commit)
          (is (null (%rl-files g "txn"))))
        (%cs-close g)
        (setf g (%cs-open role path))
        ;; A slave too: what it could not append to its log it does not
        ;; have, and its master sends it again (GH #10078).  A slave of
        ;; the files' engine kept the file, and its open applied it.
        (is (equal before (%cs-state g)) "~A" role)
        (%cs-close g)))))

(test an-id-file-that-will-not-open-once-is-not-written-again
  "The file is there: the error is the caller's, not a missing file."
  (with-cs-store (g before)
    (let ((file (namestring (graph-db::highest-transaction-id-file g)))
          (refused 0))
      (is (eq :error
              (%af-call-swapping
               'graph-db::%posix-reopen
               (lambda (old)
                 (lambda (path &rest arguments)
                   (when (and (equal file (namestring path))
                              (= 1 (incf refused)))
                     (error 'cs-error))
                   (apply old path arguments)))
               (lambda () (%cs-outcome #'%cs-commit)))))
      (is (= 1 refused))
      (is (equal before (%cs-state g))))))

(defun %cs-open-fd-p (fd)
  "True while FD is open.  %POSIX-CLOSE is inline: a test cannot swap it."
  (handler-case (<= 0 (graph-db::%posix-lseek fd 0 1))
    (error () nil)))

(test the-id-file-is-closed-again
  "After a commit, and after one that is refused."
  (with-cs-store (g before)
    (let ((file (namestring (graph-db::highest-transaction-id-file g)))
          (opened '()) (open-then '()))
      (%af-call-swapping
       'graph-db::%posix-reopen
       (lambda (old)
         (lambda (path &rest arguments)
           (let ((fd (apply old path arguments)))
             (when (equal file (namestring path))
               (push fd opened)
               (push (%cs-open-fd-p fd) open-then))
             fd)))
       (lambda ()
         (%cs-log-file g)
         (is (= 1 (length opened)))
         (is (notany #'%cs-open-fd-p opened) "refused")
         (%cs-commit)
         (is (= 2 (length opened)))
         (is (notany #'%cs-open-fd-p opened) "committed")))
      (is (every #'identity open-then) "the question is worth asking"))))

(test a-missing-id-file-is-made-again
  (with-cs-store (g before)
    (delete-file (graph-db::highest-transaction-id-file g))
    (%cs-commit)
    (is (= 2 (graph-db::load-highest-transaction-id g)))))

(test the-id-file-of-one-store-is-not-written-for-another
  (with-cs-store (g before)
    (let ((mine (graph-db::load-highest-transaction-id g)))
      (with-ix-graph (other)
        (graph-db::with-id-file (g)
          (graph-db::persist-highest-transaction-id 77 other))
        (is (= 77 (graph-db::load-highest-transaction-id other))))
      (is (= mine (graph-db::load-highest-transaction-id g))))))

;;; --- An older log file first ----------------------------------------------

(test nothing-sent-is-applied-over-an-unsettled-file
  "Of a device's hub: refused as a commit is.  Applied once the file can
be marked, which then goes.  A slave has a commit log since GH #10078,
and no file to settle: its open settles what an older engine left, or
does not open."
  (dolist (role '(:pull :ship :purge))
    (with-temp-directory (dir)
      (let* ((path (namestring dir)) (g (%cs-make role path)) (*graph* g)
             (before (%cs-state g)) (stuck-p nil)
             (old (make-pathname :name "0000000000000001" :type "txn"
                                 :defaults
                                 (graph-db::persistent-transaction-directory
                                  g))))
        (flet ((check (apply)
                 (%rl-write-file (make-array 40 :initial-element 0
                                                :element-type
                                                '(unsigned-byte 8))
                                 old)
                 (setf (graph-db::unmarked-files
                        (graph-db::transaction-manager g))
                       (list old)
                       stuck-p t)
                 (is (eq 'older-transaction-unsettled-error
                         (%cs-outcome apply))
                     "~A" role)
                 (is (equal before (%cs-state g)) "~A" role)
                 (setf stuck-p nil)
                 (is (eq :ok (%cs-outcome apply)) "~A" role)
                 (is (not (equal before (%cs-state g))) "~A" role)
                 (is (null (probe-file old)) "~A" role)))
          (with-stuck-files ((not stuck-p) (not stuck-p))
            (ecase role
              (:pull (%cs-pull g #'check))
              (:ship (%cs-ship g #'check))
              (:purge (check (lambda () (%cs-purge g)))))))
        (%cs-close g)))))

;;; A slave receives no file since GH #10078: it appends a record to its
;;; commit log.  a-received-file-that-cannot-be-marked-stops-the-next and
;;; a-limit-does-not-hide-a-received-file-that-cannot-be-marked were
;;; here; what a slave's log refuses is tests/commit-feed-tests.lisp's
;;; (a-slave-whose-append-is-refused-connects-again), and a limit during
;;; its apply is among the roles of the tests above.

(test an-unsettled-file-that-somebody-else-deletes-is-settled
  "It goes after the mark failed and before the engine has deleted it."
  (with-cs-store (g before)
    (let ((tm (graph-db::transaction-manager g))
          (file (make-pathname :name "0000000000000001" :type "txn"
                               :defaults
                               (graph-db::persistent-transaction-directory
                                g))))
      (%rl-write-file (make-array 40 :initial-element 0
                                     :element-type '(unsigned-byte 8))
                      file)
      (setf (graph-db::unmarked-files tm) (list file))
      (with-stuck-files (nil t)
        (is (eq :ok (%af-call-swapping
                     'graph-db::mark-as-committed
                     (constantly (lambda (file &key wait)
                                   (declare (ignore wait))
                                   (when (probe-file file)
                                     (delete-file file))
                                   (error "~A is gone" file)))
                     (lambda ()
                       (%cs-outcome
                        (lambda ()
                          (graph-db::settle-unmarked-files tm))))))))
      (is (null (graph-db::unmarked-files tm))))))

(test a-purge-of-nodes-that-are-not-here-changes-nothing
  (with-temp-directory (dir)
    (let* ((g (%cs-make :purge (namestring dir))) (*graph* g)
           (before (%cs-state g))
           (nobody (make-array 16 :initial-element 7
                                  :element-type '(unsigned-byte 8))))
      (is (eq :ok (%cs-outcome
                   (lambda ()
                     (graph-db::apply-peer-purge g (list nobody))))))
      (is (equal before (%cs-state g)))
      (is (null (probe-file (graph-db::peer-purge-pending-file g))))
      (%cs-close g))))

(test a-commit-that-only-read-leaves-nothing-to-settle
  "The file of a device of the files' engine cannot be marked either,
and an open that applies it again changes nothing.  A store with a
commit log has no record of it (GH #10077), a device's neither: it makes
no op of what only read (GH #10078)."
  (with-cs-store (g before :files)
    (with-stuck-files (nil nil)
      (with-transaction () (lookup-vertex (id (%cs-find "a"))))
      (is (= 1 (length (%rl-files g "txn"))))
      (is (null (graph-db::unmarked-files
                 (graph-db::transaction-manager g))))))
  (dolist (role '(:commit :peer))
    (with-cs-store (g before role)
      (let ((position (graph-db::commit-log-position
                       (graph-db::commit-log g))))
        (with-transaction () (lookup-vertex (id (%cs-find "a"))))
        (is (null (%rl-files g "txn")) "~A" role)
        (is (= position (graph-db::commit-log-position
                         (graph-db::commit-log g)))
            "~A" role)))))

(test a-file-that-cannot-go-is-listed-once
  (with-cs-store (g before)
    (let ((tm (graph-db::transaction-manager g))
          (file (make-pathname :name "0000000000000001" :type "txn"
                               :defaults
                               (graph-db::persistent-transaction-directory
                                g))))
      (%rl-write-file (make-array 40 :initial-element 0
                                     :element-type '(unsigned-byte 8))
                      file)
      (with-stuck-files (nil nil)
        (dotimes (i 2)
          (graph-db::discard-transaction-file file tm))
        (is (equal (list file) (graph-db::left-files tm)))))))

(test a-settled-file-is-never-kept-as-committed
  "It may be a refused transaction's, whatever the option says of others."
  (with-cs-store (g before)
    (let* ((tm (graph-db::transaction-manager g))
           (dir (graph-db::persistent-transaction-directory g))
           (file (make-pathname :name "0000000000000001" :type "txn"
                                :defaults dir)))
      (%rl-write-file (make-array 40 :initial-element 0
                                     :element-type '(unsigned-byte 8))
                      file)
      (setf (graph-db::unmarked-files tm) (list file))
      (let ((graph-db::*delete-committed-transaction-files* nil))
        (graph-db::settle-unmarked-files tm))
      (is (null (graph-db::unmarked-files tm)))
      (is (not (member "0000000000000001" (uiop:directory-files dir)
                       :key #'pathname-name :test #'equal))))))

(defun %cs-lock-free-p (tm)
  "Whether another thread can have TM's lock now."
  (let ((had-it (bt:make-semaphore)))
    (bt:make-thread (lambda ()
                      (graph-db::with-transaction-manager-lock (tm)
                        (bt:signal-semaphore had-it))))
    (and (bt:wait-on-semaphore had-it :timeout 0.5) t)))

(test a-pull-writes-under-the-managers-lock
  "Or a commit of the device's own could come in between."
  (loop for (role step) in '((:pull graph-db::apply-tx-write)
                             (:ship graph-db::apply-tx-write)
                             (:purge graph-db::peer-purge-node))
        do (with-temp-directory (dir)
             (let* ((g (%cs-make role (namestring dir))) (*graph* g)
                    (tm (graph-db::transaction-manager g)) (free '()))
               (%af-call-swapping
                step
                (lambda (old)
                  (lambda (&rest arguments)
                    (when (null free)
                      (push (%cs-lock-free-p tm) free))
                    (apply old arguments)))
                (lambda ()
                  (ecase role
                    (:pull (%cs-pull g))
                    (:ship (%cs-ship g))
                    (:purge (%cs-purge g)))))
               (is (equal '(nil) free) "~A" role)
               (is (%cs-lock-free-p tm) "~A, after it" role)
               (%cs-close g)))))
