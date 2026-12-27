;;;; tests/commit-plan-tests.lisp -- the application's own code in a
;;;; commit: a view's functions, canonicalizers, a count's :CURRENT-P and
;;;; NODE-GEOMETRY (GH #10043).
;;;; docs/superpowers/specs/2026-12-24-atomic-commit-design.md, sec. 4.

(in-package #:graph-db/test)

(def-suite commit-plan-suite
  :description "What application code does to a commit that calls it."
  :in graph-db-suite)

(in-suite commit-plan-suite)

;;; --- Every kind of function, each of which can be told to act -------------

(defvar *cp-act* nil
  "NIL, or a function that each application function of CP-ITEM calls with
its own name and its argument.  What it gives a canonicalizer or a reduce
function, unless NIL, is the value of that; the map function, unless it
gives that NIL, yields no more.  Set, not bound: a commit may run in a
thread of its own.")

(defun %cp-called (name argument)
  (when *cp-act* (funcall *cp-act* name argument)))

(defun cp-index-key (value) (or (%cp-called :index value) value))
(defun cp-unique-key (value) (or (%cp-called :unique value) value))
(defun cp-count-key (value) (or (%cp-called :count value) value))
(defun cp-current-p (node)
  (%cp-called :current-p node)
  (evenp (slot-value node 'size)))

(def-vertex cp-item ()
  ((tag :type string)
   (size :type integer)
   (label)
   (spot :type graph-db:geometry)
   (extra))
  :cp-graph)

(def-index cp-item size :cp-graph :canonicalize cp-index-key)
(def-unique cp-item (tag) :cp-graph :canonicalize cp-unique-key)
(def-count-index cp-item (label) :cp-graph
  :name cp-labels :current-p cp-current-p :canonicalize cp-count-key)

(def-edge cp-link () ((size :type integer)) :cp-graph)
(def-vertex cp-note () ((text :type string)) :cp-other)
(def-index cp-note text :cp-other)

(defmethod node-geometry ((node cp-item))
  (%cp-called :geometry node)
  (slot-value node 'spot))

(define-condition cp-error (error) ())

(defparameter *cp-functions*
  '(:map :reduce :index :unique :count :current-p :geometry))

;;; --- A store, one write to it, and what it reads as -----------------------

(defun %cp-new (tag size &optional (label tag))
  (make-cp-item :tag tag :size size :label label
                :spot (graph-db:make-point (float size 1d0) 50d0)))

(defun %cp-find (tag) (unique-lookup *graph* 'cp-item 'tag tag))

(defvar *cp-order* :lessp
  "The order of the view CP-BY-LABEL in a new store.")

(defun %cp-view ()
  (macrolet ((in-order (order)
               `(def-view cp-by-label ,order (cp-item :cp-graph)
                  (:map (lambda (n)
                          (or (%cp-called :map n)
                              (yield (slot-value n 'label)
                                     (slot-value n 'size)))))
                  (:reduce (lambda (keys values)
                             (or (%cp-called :reduce keys)
                                 (reduce #'+ values)))))))
    (ecase *cp-order*
      (:lessp (in-order :lessp))
      (:greaterp (in-order :greaterp)))))

(defun %cp-fill ()
  "The views and three items, in the new store *GRAPH*."
  (%cp-view)
  (def-view cp-links :lessp (cp-link :cp-graph)
    (:map (lambda (e) (yield (slot-value e 'size) nil))))
  (with-transaction ()
    (%cp-new "a" 1)
    (%cp-new "b" 2)
    (%cp-new "c" 3)))

(defun %cp-make (role path &optional (backend :skip-list))
  "A new store for ROLE, one of :COMMIT, :MEMORY and :PEER, filled."
  (let* ((g (ecase role
              (:commit (make-graph :cp-graph path :buffer-pool-size 1000
                                                  :index-backend backend))
              (:memory (graph-db::make-memory-graph :cp-graph path))
              (:peer (make-graph :cp-graph path :buffer-pool-size 1000
                                                :peer-role :device
                                                :origin-id (id16 3)
                                                :peer-host "localhost"
                                                :replication-port 0))))
         (*graph* g))
    (%cp-fill)
    g))

(defun %cp-open (role path)
  (ecase role
    (:commit (open-graph :cp-graph path :buffer-pool-size 1000
                                        :if-not-closed :recover))
    (:memory (graph-db::open-memory-graph :cp-graph path))
    (:peer (open-graph :cp-graph path :buffer-pool-size 1000
                                      :if-not-closed :recover
                                      :peer-role :device
                                      :origin-id (id16 3)
                                      :peer-host "localhost"
                                      :replication-port 0))))

(defun %cp-close (g)
  (let ((*graph* g)) (close-graph g :snapshot-p nil)))

(defmacro with-cp-store ((g path &key (role :commit) (backend :skip-list))
                         &body body)
  "BODY with G a new store at PATH, *GRAPH* too.  BODY may close it and
set G to another, or to NIL."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let* ((,path (namestring ,dir))
              (,g (%cp-make ,role ,path ,backend))
              (*graph* ,g))
         (unwind-protect (progn ,@body)
           (setf *cp-act* nil)
           (when ,g (%cp-close ,g)))))))

(defun %cp-write (write)
  "WRITE, one of :CREATE, :UPDATE and :DELETE, in the transaction."
  (ecase write
    (:create (%cp-new "d" 4))
    (:update (let ((b (copy (%cp-find "b"))))
               (setf (slot-value b 'size) 7
                     (slot-value b 'label) "bb")
               (save b)))
    (:delete (mark-deleted (%cp-find "c")))))

(defun %cp-commit (act &optional (write :create))
  "Commit WRITE, or what WRITE does when it is a function, with ACT called
by the application's functions from the end of the transaction's body on.
=> :OK, or the error."
  (unwind-protect
       (handler-case
           (with-transaction ()
             (if (functionp write) (funcall write) (%cp-write write))
             (setf *cp-act* act)
             :ok)
         (error (c) c))
    (setf *cp-act* nil)))

(defun %cp-tags (nodes)
  (sort (mapcar (lambda (n) (slot-value n 'tag)) nodes) #'string<))

(defun %cp-rows (rows)
  (mapcar (lambda (r) (list (cdr (assoc :key r)) (cdr (assoc :value r))))
          rows))

(defun %cp-state (g)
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
                                     g :collect-p t :vertex-type 'cp-item)
                       #'string< :key #'first))
      (way :unique (loop for tag in '("a" "b" "c" "d")
                         for n = (%cp-find tag)
                         collect (and n (slot-value n 'size))))
      (way :range (mapcar (lambda (n) (slot-value n 'tag))
                          (index-range g 'cp-item 'size)))
      (way :rows (map-view (lambda (key id value)
                             (declare (ignore id))
                             (list key value))
                           'cp-item 'cp-by-label :graph g :collect-p t
                                                 :include-deleted-p t))
      (way :totals (%cp-rows (invoke-graph-view 'cp-item 'cp-by-label
                                                :graph g :group-p t)))
      (way :total (%cp-rows (list (invoke-graph-view 'cp-item 'cp-by-label
                                                     :graph g))))
      (way :near (%cp-tags (mapcar #'car
                                   (find-nodes-near 'cp-item 50d0 2.5d0
                                                    1000000 :graph g))))
      (way :counts (loop for label in '("a" "b" "bb" "c" "d")
                         collect (multiple-value-list
                                  (count-index-lookup g 'cp-item '(label)
                                                      label)))))
    (nreverse state)))

(defun %cp-reopened (g role path)
  "Close G and open it again; => its state then, and the open store."
  (%cp-close g)
  (let ((g (%cp-open role path)))
    (values (%cp-state g) g)))

;;; --- An error in each call ------------------------------------------------

(defun %cp-calls (role backend write)
  "How often a commit of WRITE calls each function, a plist."
  (let ((calls '()))
    (with-cp-store (g path :role role :backend backend)
      ;; A memory graph's counts are stale until the first read.
      (%cp-state g)
      (assert (eq :ok (%cp-commit (lambda (name argument)
                                    (declare (ignore argument))
                                    (incf (getf calls name 0))
                                    nil)
                                  write))))
    calls))

(defun %cp-whole-after-p (role backend write name call)
  "True when an error in the CALLth call of NAME, in a commit of WRITE,
reaches the caller and leaves the store as it was, at once and after a
close and an open."
  (with-cp-store (g path :role role :backend backend)
    (let ((before (%cp-state g)) (n 0))
      (and (typep (%cp-commit (lambda (who argument)
                                (declare (ignore argument))
                                (when (and (eq who name) (= call (incf n)))
                                  (error 'cp-error)))
                              write)
                  'cp-error)
           (equal before (%cp-state g))
           (multiple-value-bind (then reopened)
               (%cp-reopened (shiftf g nil) role path)
             (setf g reopened)
             (equal before then))))))

(defun %cp-broken (&key (role :commit) (backend :skip-list))
  "The places (FUNCTION WRITE CALL) where an error in application code
does not leave the store as it was."
  (let ((calls (loop for write in '(:create :update :delete)
                     collect (cons write (%cp-calls role backend write)))))
    (loop for name in *cp-functions*
          do (collect-garbage)
          append
          (loop for (write . counted) in calls
                do (assert (plusp (getf counted name 0)) ()
                           "~A never calls ~A" write name)
                append
                (loop for call from 1 to (getf counted name)
                      unless (%cp-whole-after-p role backend write name call)
                        collect (list name write call))))))

(test an-error-in-application-code-changes-nothing
  "In any call of any of them, in a create, an update and a delete."
  (dolist (role '(:commit :memory :peer))
    (let ((broken (%cp-broken :role role)))
      (is (null broken) "~A: ~S" role broken))))

;;; --- Keys that no index can hold ------------------------------------------

(defun %cp-as-key (name key)
  "An act: the canonicalizer NAME gives KEY."
  (lambda (who argument)
    (declare (ignore argument))
    (when (eq who name) key)))

(defun %cp-unordered-keys ()
  (list* (make-hash-table) #c(1 2)
         (list 1 (make-hash-table)) (vector 1 (list "x" (make-hash-table)))
         (cons 1 (make-hash-table))
         #+sbcl (let ((nan (sb-kernel:make-double-float #x7FF80000 0)))
                  (list nan (list "x" nan)))
         #-sbcl '()))

(defun %cp-refused-p (condition reason)
  (and (typep condition 'index-entry-error)
       (eq reason (index-entry-error-reason condition))
       (search "Nothing was changed" (princ-to-string condition))
       t))

(test a-key-with-no-order-refuses-the-commit
  (loop for (role name backend) in '((:commit :index :skip-list)
                                     (:commit :unique :skip-list)
                                     (:commit :index :bplus-tree)
                                     (:memory :index :skip-list))
        do (with-cp-store (g path :role role :backend backend)
             (let ((before (%cp-state g)))
               (dolist (key (%cp-unordered-keys))
                 (is-true (%cp-refused-p
                           (%cp-commit (%cp-as-key name key)) :no-order)
                          "~A ~A ~S" role name key)
                 (is (equal before (%cp-state g))
                     "~A ~A ~S" role name key))))))

(test a-key-that-cannot-be-stored-refuses-the-commit
  "A bit vector has an order, and a memory graph takes one; its unique
index takes any key."
  (with-cp-store (g path :role :memory)
    (is (eq :ok (%cp-commit (%cp-as-key :unique (make-hash-table))))))
  (dolist (role '(:commit :memory))
    (with-cp-store (g path :role role)
      (let ((before (%cp-state g))
            (outcome (%cp-commit (%cp-as-key :index (copy-seq #*101)))))
        (if (eq role :memory)
            (is (eq :ok outcome))
            (progn (is-true (%cp-refused-p outcome :not-storable))
                   (is (equal before (%cp-state g)))))))))

(test a-key-too-long-for-a-b+-tree-refuses-the-commit
  "The id takes 16 octets, the text 4 more than it has, and the list that
the key of a DEF-UNIQUE is 4 again."
  (flet ((text (length) (make-string length :initial-element #\x)))
    (loop for (name most) in '((:index 4048) (:unique 4044)) do
      (with-cp-store (g path :backend :bplus-tree)
        (let ((before (%cp-state g)))
          (is-true (%cp-refused-p
                    (%cp-commit (%cp-as-key name (text (1+ most))))
                    :too-large)
                   "~A" name)
          (is (equal before (%cp-state g)) "~A" name)
          (is (eq :ok (%cp-commit (%cp-as-key name (text most))))
              "~A" name)))
      (with-cp-store (g path)
        (is (eq :ok (%cp-commit (%cp-as-key name (text 9000))))
            "~A, a skip list" name)))))

(defun %cp-long (length) (make-string length :initial-element #\k))

(test a-long-key-that-items-share-can-be-given-up
  "One of nearly a page, whose total is stored under it too; and a total
that grows to nearly a page."
  (with-cp-store (g path :backend :bplus-tree)
    (flet ((change (tag label)
             (%cp-commit nil (lambda ()
                               (let ((new (copy (%cp-find tag))))
                                 (setf (slot-value new 'label) label)
                                 (save new))))))
      (is (eq :ok (%cp-commit nil (lambda ()
                                    (dolist (tag '("d" "e" "f"))
                                      (%cp-new tag 4 (%cp-long 4000)))))))
      (is (eq :ok (change "d" "short")))
      (is (eq :ok (%cp-commit nil (lambda ()
                                    (mark-deleted (%cp-find "e"))))))
      (is (equal (list (%cp-long 4000) 4)
                 (assoc (%cp-long 4000) (first (%cp-totals g))
                        :test #'equal)))
      (is (eq :ok (change "f" "short")))
      (is (equal '((("a" 1) ("b" 2) ("c" 3) ("short" 8)) 14)
                 (%cp-totals g)))
      (loop for length from 500 to 3900 by 100
            do (is (eq :ok (%cp-commit
                            (%cp-as-key :reduce (%cp-long length))
                            (lambda ()
                              (%cp-new (format nil "n~D" length) 1 "a"))))
                   "a total of ~D" length)))))

(defun %cp-log-file (work)
  "The octets and the place of the log file of WORK, a transaction that is
refused once the file is written."
  (let ((octets nil) (place nil))
    (%cp-call-seeing-logs
     (lambda () (is (typep (%cp-commit nil work) 'cp-error)))
     (lambda (o p) (setf octets o place p) (error 'cp-error)))
    (values octets place)))

(defun %cp-long-items ()
  (%cp-new "d" 4 (%cp-long 2500))
  (%cp-new "e" 5 (%cp-long 2500)))

(test an-open-takes-a-log-file-with-a-long-key
  "As a release from before there was a limit left it."
  (with-cp-store (g path :backend :bplus-tree)
    (multiple-value-bind (octets place) (%cp-log-file #'%cp-long-items)
      (%cp-close (shiftf g nil))
      (%rl-write-file octets place)
      (setf g (%cp-open :commit path)))
    (let ((*graph* g))
      (is (equal '(1 2 3 4) (getf (%cp-state g) :unique)))
      (is (= 5 (length (getf (%cp-state g) :rows)))))))

(defun %cp-receive (g octets place)
  "Apply the log file OCTETS as a slave does what its master sends."
  (%rl-write-file octets place)
  (let ((file (graph-db::load-tx-file place)))
    (graph-db::apply-transaction-file
     (lambda ()
       (graph-db::apply-replicated-transaction
        (make-instance 'graph-db::replicated-transaction
                       :graph g
                       :transaction-id (graph-db::transaction-id file)
                       :writes (graph-db::writes file))
        g))
     place (graph-db::%posix-reopen place graph-db::+o-wronly+)
     (graph-db::transaction-manager g))))

(test a-slave-takes-a-long-key
  "Its master may keep its indexes in skip lists, which take any."
  (with-cp-store (g path :backend :bplus-tree)
    (multiple-value-bind (octets place) (%cp-log-file #'%cp-long-items)
      (finishes (%cp-receive g octets place)))
    (is (equal '(1 2 3 4) (getf (%cp-state g) :unique)))
    (is (= 5 (length (getf (%cp-state g) :rows))))))

(test a-slave-filters-what-its-master-sends
  "Such a transaction has no plan, where its own are filtered."
  (with-cp-store (g path)
    (multiple-value-bind (octets place)
        (%cp-log-file (lambda ()
                        (%cp-new "d" 4)
                        (%cp-new "e" 9)
                        (%cp-write :update)))
      (change-class g 'graph-db::slave-graph)
      (unwind-protect
           (progn
             (setf (graph-db:replication-filter g)
                   (lambda (node) (> 5 (slot-value node 'size))))
             (%cp-receive g octets place)
             (is (equal '(1 nil 3 4) (getf (%cp-state g) :unique)))
             (is (null (%cp-find "e")))
             (is (equal '((("a" 1) ("c" 3) ("d" 4)) 8) (%cp-totals g))))
        (change-class g 'graph-db::graph)))))

(test a-device-takes-a-long-key-and-a-purge-of-it
  (with-temp-directory (dir)
    (let* ((g (make-graph :cp-graph (namestring dir) :buffer-pool-size 1000
                          :index-backend :bplus-tree :peer-role :device
                          :origin-id (id16 3) :peer-host "localhost"
                          :replication-port 0))
           (*graph* g))
      (unwind-protect
           (progn
             (%cp-fill)
             (multiple-value-bind (octets place)
                 (%cp-log-file #'%cp-long-items)
               (%rl-write-file octets place)
               (let ((file (graph-db::load-tx-file place)))
                 (delete-file place)
                 (finishes
                   (graph-db::apply-peer-authored-op
                    g (graph-db::make-peer-op
                       :kind :authored :op-id (graph-db::gen-op-id)
                       :origin (id16 7) :lamport 9
                       :tx-id (graph-db::transaction-id file)
                       :writes (graph-db::writes file))))))
             (is (= 5 (length (getf (%cp-state g) :rows))))
             (finishes (graph-db::apply-peer-purge
                        g (list (id (%cp-find "d")))))
             (is (= 4 (length (getf (%cp-state g) :rows)))))
        (%cp-close g)))))

(test an-open-does-not-say-that-nothing-was-changed
  "An entry is checked, and refused with INDEX-ENTRY-ERROR, only where that
is so: the open has stored the node by then."
  (with-cp-store (g path)
    (multiple-value-bind (octets place) (%cp-log-file (lambda ()
                                                        (%cp-new "d" 4)))
      (%cp-close (shiftf g nil))
      (%rl-write-file octets place))
    (setf *cp-act* (lambda (who node)
                     (declare (ignore node))
                     (when (eq who :map)
                       (yield (list "z" (make-hash-table)) 4)
                       t)))
    (let ((outcome (handler-case (%cp-open :commit path)
                     (error (c) c))))
      (is (typep outcome 'error))
      (is (not (typep outcome 'index-entry-error))))))

(test an-old-key-with-no-order-refuses-the-commit
  "The one a function gives for the node as it was: it is searched for."
  (dolist (key (%cp-unordered-keys))
    (loop for (name was) in '((:index 2) (:unique "b") (:map "b")) do
      (with-cp-store (g path)
        (let ((before (%cp-state g)))
          (is-true (%cp-refused-p
                    (%cp-commit
                     (lambda (who argument)
                       (cond ((not (eq who name)) nil)
                             ((not (eq who :map))
                              (when (equal argument was) key))
                             ((equal was (slot-value argument 'tag))
                              (yield key 1)
                              t)))
                     (lambda ()
                       (let ((b (copy (%cp-find "b"))))
                         (setf (slot-value b 'tag) "e"
                               (slot-value b 'size) 7)
                         (save b))))
                    :no-order)
                   "~A ~S" name key)
          (is (equal before (%cp-state g)) "~A ~S" name key))))))

(test a-key-of-each-ordered-kind-is-taken
  (with-cp-store (g path)
    (dolist (key (list 1 1.5 'a "x" '(1 . 2) (vector 1 "x")
                       (local-time:now) (uuid:make-v4-uuid) (id16 7)))
      (let ((outcome (%cp-commit (%cp-as-key :index key)
                                 (lambda ()
                                   (%cp-new (princ-to-string key) 4)))))
        (is (eq :ok outcome) "~S: ~A" key outcome)))))

(test a-view-entry-that-cannot-be-stored-refuses-the-commit
  "A row, for its key or its value, and the total that a row changes."
  (dolist (backend '(:skip-list :bplus-tree))
    (with-cp-store (g path :backend backend)
      (let ((before (%cp-state g)) (table (make-hash-table)))
        (flet ((refused-p (reason act)
                 (and (%cp-refused-p
                       (%cp-commit act (lambda () (%cp-new "d" 4 "a")))
                       reason)
                      (equal before (%cp-state g)))))
          (loop for (key value reason)
                  in `((,table 1 :no-order) ("x" ,table :not-storable)
                       (,(copy-seq #*101) 1 :not-storable)
                       ,@(when (eq backend :bplus-tree)
                           `((,(make-string 4100 :initial-element #\x) 1
                              :too-large))))
                do (is-true (refused-p reason
                                       (lambda (who argument)
                                         (declare (ignore argument))
                                         (when (eq who :map)
                                           (yield key value)
                                           t)))
                            "~A ~S ~S" backend key value))
          (is-true (refused-p :not-storable (%cp-as-key :reduce table))
                   "~A, a total" backend))))))

(test a-bulk-load-refuses-a-node-that-cannot-be-stored
  "It writes no log file, which would show it before the plan."
  (with-cp-store (g path)
    (let ((before (%cp-state g)))
      (setf (graph-db:wal-suppressed-p g) t)
      (dolist (write (list (lambda () (%cp-new "d" 4))
                           (lambda () (save (copy (%cp-find "b"))))))
        ;; Each with a node before it and one after it that can be.
        (is (typep (%cp-commit nil (lambda ()
                                     (%cp-new "e" 5)
                                     (setf (slot-value (funcall write) 'extra)
                                           (make-hash-table))
                                     (%cp-new "f" 6)))
                   'serialization-error))
        (is (equal before (%cp-state g))))
      (is (eq :ok (%cp-commit nil))))))

;;; --- What the functions read ----------------------------------------------

(test a-function-reads-a-node-as-the-commit-makes-it
  "With its revision, its commit's epoch and its store."
  (dolist (role '(:commit :memory))
    (with-cp-store (g path :role role)
      (%cp-state g)                     ; a memory graph's counts
      (loop for (write tag) in '((:create "d") (:update "b")) do
        (let ((seen '()))
          (flet ((facts (node)
                   (list (slot-value node 'size) (graph-db::revision node)
                         (graph-db::commit-epoch node)
                         (eq g (graph-db::node-graph node)))))
            (is (eq :ok (%cp-commit
                         (lambda (who node)
                           (when (member who '(:map :current-p :geometry))
                             (push (cons who (facts node)) seen))
                           nil)
                         write)))
            (let ((now (facts (%cp-find tag))))
              (dolist (who '(:map :current-p :geometry))
                (is (equal (list now)
                           (loop for (name . facts) in seen
                                 when (and (eq name who)
                                           (= (first now) (first facts)))
                                   collect facts))
                    "~A ~A ~A" role write who))
              (is (every #'fifth seen) "~A ~A" role write))))))))

(test a-function-may-read-in-a-transaction-and-change-its-own-copy
  "Neither is a write of the commit's transaction."
  (dolist (role '(:commit :memory))
    (with-cp-store (g path :role role)
      (let ((read '()))
        (is (eq :ok (%cp-commit
                     (lambda (who node)
                       (when (eq who :map)
                         (push (with-transaction ()
                                 (slot-value (%cp-find "a") 'size))
                               read)
                         (when (= 7 (slot-value node 'size))
                           (setf (slot-value (copy node) 'size) 99)))
                       nil)
                     :update)))
        (is (equal '(1 1) read) "~A" role)
        (is (equal '(1 7 3 nil) (getf (%cp-state g) :unique)) "~A" role)))))

(test a-functions-reading-transaction-is-not-logged
  "It took the next id and came first in the log: a slave that caught up
then passed the outer commit by, as older."
  (with-temp-directory (dir)
    (let ((path (namestring dir)) (g nil))
      (flet ((ids () (loop for log in (%rl-logged-ids g) append log)))
        (unwind-protect
             (progn
               ;; A master of the files' engine: its replication
               ;; log is what is read here.
               (setf g (let ((graph-db::*commits-to-files-p* t))
                         (apply #'make-graph :cp-graph path
                                :buffer-pool-size 1000 *rl-master*)))
               (let* ((*graph* g) (committed '()) (before nil)
                      (graph-db:*after-commit-hooks*
                        (cons (lambda (tx)
                                (push (graph-db::transaction-id tx)
                                      committed))
                              graph-db:*after-commit-hooks*)))
                 (%cp-fill)
                 (setf before (ids)
                       committed '())
                 (is (eq :ok (%cp-commit
                              (lambda (who argument)
                                (declare (ignore argument))
                                (when (eq who :map)
                                  (with-transaction () (%cp-find "a")))
                                nil))))
                 (is (equal (append before (last committed)) (ids)))
                 (is (= 1 (length committed)))
                 (is (null (graph-db::minimum-start-transaction-id
                            (graph-db::transaction-manager g))))))
          (when g (%cp-close g)))))))

(test a-slave-plans-what-its-filter-keeps
  "A node that leaves the subset is deleted, one outside it never made."
  (with-cp-store (g path)
    (change-class g 'graph-db::slave-graph)
    (unwind-protect
         (progn
           (setf (graph-db:replication-filter g)
                 (lambda (node) (> 5 (slot-value node 'size))))
           (is (eq :ok (%cp-commit nil (lambda ()
                                         (%cp-new "d" 4)
                                         (%cp-new "e" 9)
                                         (%cp-write :update)))))
           (let ((state (%cp-state g)))
             (is (equal '(1 nil 3 4) (getf state :unique)))
             (is (equal '("a" "c" "d") (getf state :range)))
             (is (null (%cp-find "e")))
             (is (equal '((("a" 1) ("c" 3) ("d" 4)) 8) (%cp-totals g)))))
      (change-class g 'graph-db::graph))))

;;; --- After a refusal ------------------------------------------------------

(defun %cp-refuse (&optional (write :create))
  "A commit of WRITE that an error in its last index refuses."
  (assert (typep (%cp-commit (lambda (who argument)
                               (declare (ignore argument))
                               (when (eq who :index) (error 'cp-error)))
                             write)
                 'cp-error)))

(test a-refused-copy-can-be-saved-again
  (dolist (role '(:commit :memory))
    (with-cp-store (g path :role role)
      (let ((b nil) (was (graph-db::revision (%cp-find "b"))))
        (%cp-refuse (lambda ()
                      (setf b (copy (%cp-find "b")))
                      (setf (slot-value b 'size) 7)
                      (save b)))
        (is (= was (graph-db::revision b)))
        (with-transaction () (save (copy b)))
        (is (= (1+ was) (graph-db::revision (%cp-find "b"))))
        (is (equal '(1 7 3 nil) (getf (%cp-state g) :unique)))))))

(defun %cp-call-seeing-logs (function see)
  "Call FUNCTION; SEE gets the octets and the place of each log file that
is to be put in its place.  Of a store with a commit log (GH #10077):
what the file of each record would be, and where, before it is
appended; an open applies such a file as one an older engine left."
  (%af-call-swapping
   'graph-db::commit-log-append
   (lambda (old)
     (lambda (log id body crc)
       (let ((octets (copy-seq body)))
         (graph-db::serialize-uint64 octets id
                                     graph-db::+tx-header-id-offset+)
         (funcall see octets
                  (merge-pathnames
                   (format nil "~16,'0X.txn" id)
                   (graph-db::commit-log-directory log))))
       (funcall old log id body crc)))
   (lambda ()
     (%af-call-swapping
      'graph-db::%posix-rename
      (lambda (old)
        (lambda (from to)
          (when (search ".txn" (namestring to))
            (funcall see (%rl-octets from) to))
          (funcall old from to)))
      function))))

(test a-refusal-in-the-plan-leaves-the-store-working
  "For the next commit, a replay of a log file, and a close and an open."
  (dolist (role '(:commit :memory))
    (with-cp-store (g path :role role)
      (flet ((holds (&rest sizes)
               (is (equal sizes (getf (%cp-state g) :unique)) "~A" role)))
        (%cp-refuse)
        (holds 1 2 3 nil)
        (is (eq :ok (%cp-commit nil :delete)))
        (holds 1 2 nil nil)
        (%cp-refuse)
        (let ((octets nil) (place nil))
          (%cp-call-seeing-logs
           (lambda ()
             (is (typep (%cp-commit nil :update) 'cp-error)))
           (lambda (o p) (setf octets o place p) (error 'cp-error)))
          (holds 1 2 nil nil)
          (%cp-close (shiftf g nil))
          (%rl-write-file octets place)
          (setf g (%cp-open role path)))
        (let ((*graph* g))
          (holds 1 7 nil nil)
          (%cp-refuse)
          (is (eq :ok (%cp-commit nil :create)))
          (holds 1 7 nil 4)
          (let ((state (%cp-state g)))
            (multiple-value-bind (then reopened)
                (%cp-reopened (shiftf g nil) role path)
              (setf g reopened)
              (is (equal state then) "~A" role))))))))

;;; --- Places and counts ----------------------------------------------------

(defun %cp-wide ()
  "The write of an item whose cells are far coarser than a point's."
  (make-cp-item :tag "w" :size 9 :label "w"
                :spot (graph-db:make-polygon
                       '(((10d0 10d0) (40d0 10d0) (40d0 40d0) (10d0 40d0)
                          (10d0 10d0))))))

(defun %cp-coarsest (g)
  (graph-db::spatial-index-coarsest-precision
   (first (graph-db::all-spatial-indexes g))))

(defun %cp-coarsenings-heard (act)
  "Commit %CP-WIDE with ACT.  => how it ended, and for each warning about
the index's precision whether the commit was made by then."
  (let ((heard '()) (tx nil))
    (values (handler-bind
                ((warning
                   (lambda (c)
                     (when (search "coarsened" (princ-to-string c))
                       (push (transaction-committed-p tx) heard)
                       (muffle-warning c)))))
              (%cp-commit act (lambda ()
                                (setf tx graph-db::*transaction*)
                                (%cp-wide))))
            heard)))

(test the-coarsening-warning-comes-after-the-commit
  "And a refused commit neither coarsens the index nor says so."
  (dolist (role '(:commit :memory :peer))
    (with-cp-store (g path :role role)
      (%cp-state g)                     ; a memory graph's counts
      (let ((fine (%cp-coarsest g)))
        (multiple-value-bind (outcome heard)
            (%cp-coarsenings-heard (lambda (who argument)
                                     (declare (ignore argument))
                                     (when (eq who :count)
                                       (error 'cp-error))))
          (is (typep outcome 'cp-error))
          (is (null heard) "~A" role)
          (is (= fine (%cp-coarsest g)) "~A" role))
        (is (equal '(:ok (t))
                   (multiple-value-list (%cp-coarsenings-heard nil))))
        (is (> fine (%cp-coarsest g)))))))

(test a-count-on-a-memory-or-peer-graph-is-planned
  "Its functions run before the commit takes effect."
  (dolist (role '(:memory :peer))
    (loop for (name write) in '((:count :create) (:current-p :update))
          do (is-true (%cp-whole-after-p role :skip-list write name 1)
                      "~A ~A" role name))))

(defun %cp-count (label)
  (multiple-value-list (count-index-lookup *graph* 'cp-item '(label) label)))

(test labels-of-one-value-count-as-one
  "1 and 1.0 are one key of the index, in one transaction too."
  (dolist (role '(:commit :memory :peer))
    (with-cp-store (g path :role role)
      (%cp-count 1)
      (with-transaction ()
        (%cp-new "d" 4 1)
        (%cp-new "e" 5 1d0)
        (%cp-new "f" 6 1f0))
      (is (equal '(3 2) (%cp-count 1)) "~A" role)
      (is (equal '(3 2) (%cp-count 1d0)) "~A" role)
      (with-transaction ()
        (mark-deleted (%cp-find "d"))
        (mark-deleted (%cp-find "e")))
      (is (equal '(1 1) (%cp-count 1)) "~A" role))))

(test a-predicate-may-read-a-count
  "A read of a memory graph's stale counts builds them, also while a commit
asks for them."
  (dolist (role '(:memory :commit))
    (with-cp-store (g path :role role)
      (setf (graph-db::count-indexes-stale-p g) t)
      (is (eq :ok (%cp-commit (lambda (who argument)
                                (declare (ignore argument))
                                (when (eq who :current-p)
                                  (setf *cp-act* nil)
                                  (%cp-count "a")
                                  nil)))))
      (is (equal '((1 0) (1 1) (1 0) (1 1))
                 (mapcar #'%cp-count '("a" "b" "c" "d")))
          "~A" role))))

;;; --- A function that writes -----------------------------------------------

(defparameter *cp-ways-to-write*
  `((:make ,(lambda (node other)
              (declare (ignore node other))
              (%cp-new "z" 9)))
    (:set ,(lambda (node other)
             (declare (ignore other))
             (setf (slot-value node 'size) 44)))
    (:set ,(lambda (node other)
             (declare (ignore other))
             (slot-makunbound node 'label)))
    (:save ,(lambda (node other)
              (declare (ignore node))
              (save (copy other))))
    (:delete ,(lambda (node other)
                (declare (ignore node))
                (mark-deleted other)))
    (:commit ,(lambda (node other)
                (declare (ignore node other))
                (with-transaction () (%cp-new "z" 9)))))
  "Each a function of the node that the commit makes, and of another.")

(defparameter *cp-write-reports*
  '((:make . "to make the node") (:set . "to set ") (:save . "to save ")
    (:delete . "to delete ") (:commit . "to commit another transaction"))
  "What the error says of each.")

(defun %cp-commit-that-writes (name write)
  "Commit an item; its function NAME, or a commit validator, calls WRITE."
  (let* ((other (%cp-find "a")) (node nil)
         (graph-db:*commit-validators*
           (cons (lambda (tx graph)
                   (declare (ignore tx graph))
                   (%cp-called :validator nil))
                 graph-db:*commit-validators*)))
    (%cp-commit (lambda (who argument)
                  (declare (ignore argument))
                  (when (eq who name) (funcall write node other))
                  nil)
                (lambda () (setf node (%cp-new "d" 4))))))

(test a-function-that-writes-refuses-the-commit
  "GH #10053.  Whichever function it is, and whatever it writes: the store
reads as before, at once and after an open, and takes the next commit."
  (loop
    for (role . names) in '((:commit . #1=(:map :reduce :index :unique :count
                                           :current-p :geometry :validator))
                            (:memory . #1#) (:peer :map))
    do (dolist (name names)
         (with-cp-store (g path :role role)
           (let ((before (%cp-state g)))
             (loop for (operation write) in *cp-ways-to-write*
                   for outcome = (%cp-commit-that-writes name write)
                   do (is (typep outcome 'write-during-commit-error)
                          "~A ~A ~A: ~A" role name operation outcome)
                      (when (typep outcome 'write-during-commit-error)
                        (is (eq operation
                                (write-during-commit-error-operation
                                 outcome)))
                        (is (search (cdr (assoc operation
                                                *cp-write-reports*))
                                    (princ-to-string outcome))))
                      (is (equal before (%cp-state g))
                          "~A ~A ~A" role name operation))
             (multiple-value-bind (then reopened)
                 (%cp-reopened (shiftf g nil) role path)
               (setf g reopened)
               (is (equal before then) "~A ~A, opened again" role name)
               (let ((*graph* g))
                 (is (eq :ok (%cp-commit nil))))))))))

(test a-function-that-sets-an-updated-node-refuses-the-commit
  "GH #10053."
  (with-cp-store (g path)
    (let ((before (%cp-state g)))
      (is (typep (%cp-commit (lambda (who node)
                               (when (and (eq who :map)
                                          (= 7 (slot-value node 'size)))
                                 (setf (slot-value node 'size) 44)))
                             :update)
                 'write-during-commit-error))
      (is (equal before (%cp-state g))))))

(test a-weight-set-in-a-commit-refuses-it
  "GH #10053.  An edge's weight is stored too, and is not in its data."
  (with-cp-store (g path)
    (let* ((link nil)
           (graph-db:*commit-validators*
             (cons (lambda (tx graph)
                     (declare (ignore tx graph))
                     (when *cp-act* (setf (weight link) 5.0)))
                   graph-db:*commit-validators*)))
      (is (typep (%cp-commit (constantly nil)
                             (lambda ()
                               (setf link (make-cp-link
                                           :from (%cp-find "a")
                                           :to (%cp-find "b") :size 1))))
                 'write-during-commit-error))
      (is (null (map-edges #'identity g :collect-p t :edge-type 'cp-link))))))

(test a-function-may-commit-to-another-store
  "It holds no lock of the other's, and the other's commit is whole."
  (with-temp-directory (dir)
    (let ((other (make-graph :cp-other (namestring dir)
                             :buffer-pool-size 1000)))
      (unwind-protect
           (with-cp-store (g path)
             (is (eq :ok
                     (%cp-commit
                      (lambda (who argument)
                        (declare (ignore argument))
                        (when (eq who :geometry)
                          (with-transaction (:graph other)
                            (make-cp-note :text "seen")))
                        nil))))
             (is (= 1 (length (map-vertices #'identity other
                                            :collect-p t)))))
        (let ((*graph* other)) (close-graph other :snapshot-p nil))))))

(test a-commit-inside-one-to-another-store-is-still-inside
  "GH #10053.  A function commits to another store, one of whose functions
commits to this one: refused, and one that only reads is not."
  (with-temp-directory (dir)
    (let ((other (make-graph :cp-other (namestring dir)
                             :buffer-pool-size 1000)))
      (unwind-protect
           (with-cp-store (g path)
             (flet ((outcome (work &aux (begun nil))
                      (let ((graph-db:*commit-validators*
                              (cons (lambda (tx graph)
                                      (declare (ignore tx))
                                      (when (eq graph other)
                                        (with-transaction (:graph g)
                                          (let ((*graph* g))
                                            (funcall work)))))
                                    graph-db:*commit-validators*)))
                        (%cp-commit
                         (lambda (who argument)
                           (declare (ignore argument))
                           (when (and (eq who :geometry) (not begun))
                             (setf begun t)
                             (with-transaction (:graph other)
                               (make-cp-note :text "seen")))
                           nil)))))
               (let ((before (%cp-state g)))
                 (is (typep (outcome (lambda () (%cp-new "z" 9)))
                            'write-during-commit-error))
                 (is (equal before (%cp-state g))))
               (is (eq :ok (outcome (lambda () (%cp-find "a")))))
               (is (equal '(1 2 3 4) (getf (%cp-state g) :unique)))))
        (let ((*graph* other)) (close-graph other :snapshot-p nil))))))

(test a-commit-inside-one-to-a-store-of-its-clock-takes-an-id-of-its-own
  "GH #10053.  Two stores share a system clock, and a function commits to the
other: the id that the plan was made with is that commit's by then."
  (with-temp-directory (sys)
    (with-temp-directory (cdir)
      (with-temp-directory (dir)
        (let ((graph-db::*system-directory* (namestring sys))
              (graph-db::*store-registry* nil)
              (clock (open-system-clock (namestring cdir)))
              (ids '()))
          (unwind-protect
               (flet ((store (name place)
                        (make-graph name
                                    (namestring (merge-pathnames place dir))
                                    :buffer-pool-size 1000
                                    :system-clock clock)))
                 (let* ((g (store :cp-graph "one/"))
                        (other (store :cp-other "two/"))
                        (*graph* g))
                   (unwind-protect
                        (let ((graph-db:*after-commit-hooks*
                                (list (lambda (tx)
                                        (push (graph-db::transaction-id tx)
                                              ids)))))
                          (%cp-fill)
                          (setf ids '())
                          (is (eq :ok
                                  (%cp-commit
                                   (lambda (who argument)
                                     (declare (ignore argument))
                                     (when (and (eq who :geometry) (null ids))
                                       (with-transaction (:graph other)
                                         (make-cp-note :text "seen")))
                                     nil))))
                          (is (= 2 (length ids)))
                          (is (apply #'> ids))
                          (is (eql (first ids)
                                   (graph-db::commit-epoch
                                    (%cp-find "d")))))
                     (dolist (s (list g other))
                       (let ((*graph* s))
                         (close-graph s :snapshot-p nil))))))
            (close-system-clock clock)))))))

;;; --- A commit and its replay ----------------------------------------------

(defun %cp-call-copying (dir name work)
  "Call WORK on a new store of the graph NAME in DIR.  => a copy of the
store from before, and the log files of WORK, newest first, each a name
and its octets."
  (let ((live (namestring (merge-pathnames "live/" dir)))
        (dead (namestring (merge-pathnames "dead/" dir)))
        (logs '()))
    (flet ((call (g function)
             (let ((*graph* g))
               (unwind-protect (funcall function) (%cp-close g)))))
      (call (make-graph name live :buffer-pool-size 1000)
            (constantly nil))
      (graph-db::%copy-directory-tree live dead)
      (call (open-graph name live :buffer-pool-size 1000)
            (lambda ()
              (%cp-call-seeing-logs
               work
               (lambda (octets place)
                 (push (cons (file-namestring place) octets) logs))))))
    (values dead logs)))

(test a-replay-inside-a-plan-is-no-part-of-it
  "A function may open a store that was killed; here its commit is refused."
  (with-temp-directory (dir)
    (multiple-value-bind (dead logs)
        (%cp-call-copying dir :cp-other
                          (lambda ()
                            (with-transaction () (make-cp-note :text "x"))))
      (with-cp-store (g path)
        (let ((other (open-graph :cp-other dead :buffer-pool-size 1000)))
          (unwind-protect
               (progn
                 (is (typep (%cp-commit
                             (lambda (who argument)
                               (declare (ignore argument))
                               (when (and logs (eq who :geometry))
                                 (destructuring-bind (name . octets)
                                     (pop logs)
                                   (let ((*graph* other))
                                     (%cp-replay other name octets))))
                               (when (eq who :count) (error 'cp-error))))
                            'cp-error))
                 (is (null logs))
                 (is (equal '("x")
                            (mapcar (lambda (n) (slot-value n 'text))
                                    (index-range other 'cp-note 'text)))))
            (%cp-close other)))))))

(defun %cp-entries (g)
  "Every entry of every index of G, in order, by the index's name."
  (let ((entries '()))
    (labels ((add (name map)
               (when map
                 (push (list name
                             (loop with cursor = (graph-db::make-cursor map)
                                   for node = (graph-db::cursor-next cursor
                                                                     :eoc)
                                   until (eq node :eoc)
                                   collect (list (graph-db::%sn-key node)
                                                 (graph-db::%sn-value node))))
                       entries)))
             (add-each (kind table map-of)
               (when table
                 (maphash (lambda (key index)
                            (add (list kind key) (funcall map-of index)))
                          table))))
      (maphash (lambda (class group)
                 (add-each class (graph-db::view-group-table group)
                           #'graph-db::view-skip-list))
               (graph-db::views g))
      (add-each :unique (graph-db::unique-indexes g)
                #'graph-db::unique-index-skip-list)
      (add-each :index (graph-db::secondary-indexes g)
                #'graph-db::slot-index-skip-list)
      (add-each :count (graph-db::count-indexes g)
                #'graph-db::count-index-skip-list)
      (add-each :spatial (graph-db::spatial-indexes g)
                #'graph-db::spatial-index-skip-list))
    (sort entries #'string< :key (lambda (e) (prin1-to-string (first e))))))

(defun %cp-random-commit (next number)
  "A transaction of one to five writes that NEXT chooses, some to a node
it wrote before.  NUMBER keeps the tags apart."
  (with-transaction ()
    (let ((nodes (map-vertices #'identity *graph* :collect-p t
                                                  :vertex-type 'cp-item)))
      (dotimes (i (1+ (funcall next 5)))
        (let ((node (when nodes (nth (funcall next (length nodes)) nodes)))
              (label (format nil "l~D" (funcall next 6)))
              (size (funcall next 20)))
          (flet ((change ()
                   (let ((new (copy (lookup-vertex (id node)))))
                     (setf (slot-value new 'tag)
                           (format nil "u~D-~D-~D" number i
                                   (funcall next 1000000))
                           (slot-value new 'spot)
                           (graph-db:make-point
                            (float (funcall next 100) 1d0) 50d0)
                           (slot-value new 'size) size
                           (slot-value new 'label)
                           (if (zerop (funcall next 8)) nil label))
                     (save new))))
            (ecase (if node (funcall next 5) 0)
              ((0 1) (let ((new (%cp-new (format nil "t~D-~D" number i)
                                         size label)))
                       (case (funcall next 4)
                         (0 (setf (slot-value new 'size) (1+ size)))
                         (1 (mark-deleted new)))))
              (2 (change))
              (3 (change) (when (zerop (funcall next 2)) (change)))
              (4 (setf nodes (remove node nodes))
               (when (zerop (funcall next 3)) (change))
               (mark-deleted (lookup-vertex (id node)))))))))))

(defun %cp-differences (a b)
  (loop for (name entries) in a
        for (other-name others) in b
        unless (and (equal name other-name) (equalp entries others))
          collect (list name (set-difference entries others :test #'equalp)
                        (set-difference others entries :test #'equalp))))

(defun %cp-replay (g name octets)
  "Apply the log file NAME of OCTETS as an open does the one a kill left;
to a store with a commit log, as its open applies a record (GH #10077)."
  (if (graph-db::commit-log g)
      (graph-db::%replay-record
       g (parse-integer (pathname-name name) :radix 16) octets t)
      (let ((place (merge-pathnames
                    name (graph-db::persistent-transaction-directory g))))
        (%rl-write-file octets place)
        (graph-db::%recover-transaction-file g place t))))

(test a-commit-stores-what-its-replay-stores
  "300 commits, and their log files applied to a copy of the store from
before them."
  (dolist (backend '(:skip-list :bplus-tree))
    (with-temp-directory (dir)
      (let* ((live (merge-pathnames "live/" dir))
             (dead (merge-pathnames "dead/" dir))
             (logs '()))
        (flet ((after (path work)
                 "The state and the entries of the store at PATH after WORK."
                 (let* ((g (%cp-open :commit (namestring path))) (*graph* g))
                   (unwind-protect (progn (funcall work g)
                                          (list (%cp-state g) (%cp-entries g)))
                     (%cp-close g)))))
          (%cp-close (%cp-make :commit (namestring live) backend))
          (graph-db::%copy-directory-tree live dead)
          (let ((committed
                  (after live
                         (lambda (g)
                           (declare (ignore g))
                           (let ((next (%bpt-numbers 5)))
                             (%cp-call-seeing-logs
                              (lambda ()
                                (dotimes (i 300) (%cp-random-commit next i)))
                              (lambda (octets place)
                                (push (cons (file-namestring place) octets)
                                      logs)))))))
                (replayed
                  (after dead
                         (lambda (g)
                           (loop for (name . octets) in (reverse logs)
                                 do (%cp-replay g name octets))))))
            (is (= 300 (length logs)))
            (is (null (loop for (way read) on (first committed) by #'cddr
                            unless (equal read (getf (first replayed) way))
                              collect way)))
            (is (null (%cp-differences (second committed)
                                       (second replayed))))))))))

;;; --- Views and their totals -----------------------------------------------

(defvar *cp-kind* nil
  "The kind of store that WITH-EACH-CP-STORE is at, for a message.")

(defmacro with-each-cp-store ((g path role) &body body)
  "BODY with a store of each kind in turn, CP-BY-LABEL in either order."
  (let ((order (gensym "ORDER")) (backend (gensym "BACKEND")))
    `(loop for (,order ,role ,backend)
             in '((:lessp :commit :skip-list) (:greaterp :commit :skip-list)
                  (:lessp :commit :bplus-tree) (:greaterp :commit :bplus-tree)
                  (:lessp :memory :skip-list) (:greaterp :memory :skip-list))
           do (let ((*cp-order* ,order)
                    (*cp-kind* (list ,order ,role ,backend)))
                (with-cp-store (,g ,path :role ,role :backend ,backend)
                  ,@body)))))

(defun %cp-by-key (totals)
  (sort (copy-list totals) #'string<
        :key (lambda (r) (princ-to-string (first r)))))

(defun %cp-totals (g)
  "The totals of CP-BY-LABEL by their keys, and the one over all keys."
  (flet ((read-view (&rest options)
           (apply #'invoke-graph-view 'cp-item 'cp-by-label :graph g options)))
    (list (%cp-by-key (%cp-rows (read-view :group-p t)))
          (cdr (assoc :value (read-view))))))

(defun %cp-scanned-totals (g)
  "What %CP-TOTALS should be, by the nodes."
  (let ((totals '()))
    (map-vertices (lambda (n)
                    (let ((total (assoc (slot-value n 'label) totals
                                        :test #'equal)))
                      (if total
                          (incf (second total) (slot-value n 'size))
                          (push (list (slot-value n 'label)
                                      (slot-value n 'size))
                                totals))))
                  g :vertex-type 'cp-item)
    (list (%cp-by-key totals)
          (and totals (reduce #'+ totals :key #'second)))))

(test a-replay-counts-a-transaction-once
  "GH #10039.  The log file of a commit that is whole, applied again."
  (with-each-cp-store (g path role)
    (dolist (write '(:create :update :delete))
      (let ((octets nil) (place nil))
        (%cp-call-seeing-logs
         (lambda () (is (eq :ok (%cp-commit nil write))))
         (lambda (o p) (setf octets o place p)))
        (let ((state (%cp-state g)))
          (%cp-close (shiftf g nil))
          ;; A memory graph's log files are its journal, and stay.
          (unless (probe-file place) (%rl-write-file octets place))
          (setf g (%cp-open role path)
                *graph* g)
          (is (equal state (%cp-state g)) "~A ~A" *cp-kind* write)
          (is (equal (%cp-scanned-totals g) (%cp-totals g))
              "~A ~A" *cp-kind* write))))))

(test a-replay-stores-what-the-functions-give-now
  "Over the row and the totals that are there."
  (dolist (backend '(:skip-list :bplus-tree))
    (with-cp-store (g path :backend backend)
      (let ((log nil))
        (%cp-call-seeing-logs
         (lambda () (is (eq :ok (%cp-commit nil))))
         (lambda (octets place)
           (setf log (cons (file-namestring place) octets))))
        (setf *cp-act* (lambda (who node)
                         (when (eq who :map)
                           (yield (slot-value node 'label) 90)
                           t)))
        (%cp-replay g (car log) (cdr log))
        (setf *cp-act* nil)
        (is (equal '(("a" 1) ("b" 2) ("c" 3) ("d" 90))
                   (%cp-by-key (getf (%cp-state g) :rows))))
        (is (equal '((("a" 1) ("b" 2) ("c" 3) ("d" 90)) 96)
                   (%cp-totals g)))))))

(test a-key-is-stored-as-it-was-yielded-last
  "1 and 1.0 are one key to the index, and two to a reader."
  (dolist (role '(:commit :memory))
    (with-cp-store (g path :role role)
      (dolist (label '(1 1d0))
        (with-transaction ()
          (if (eql label 1)
              (%cp-new "d" 4 label)
              (let ((d (copy (%cp-find "d"))))
                (setf (slot-value d 'label) label)
                (save d))))
        (let ((entries (%cp-entries g)))
          (regenerate-view g 'cp-item 'cp-by-label)
          (is (equal (prin1-to-string entries)
                     (prin1-to-string (%cp-entries g)))
              "~A ~S" role label))))))

(test a-node-that-yields-nothing-changes-no-view
  (with-each-cp-store (g path role)
    (flet ((entries ()
             (rest (assoc '(cp-item cp-by-label) (%cp-entries g)
                          :test #'equal))))
      (dolist (empty-p '(nil t))
        (when empty-p
          (with-transaction ()
            (dolist (tag '("a" "b" "c")) (mark-deleted (%cp-find tag)))))
        (let ((before (entries)))
          (is-true before)
          (is (eq :ok (%cp-commit (lambda (who argument)
                                    (declare (ignore argument))
                                    (eq who :map))
                                  (lambda ()
                                    (%cp-new (if empty-p "e" "d") 4)))))
          (is (equalp before (entries)) "~A ~A" *cp-kind* empty-p))))))

(test a-view-with-no-rows-has-no-total
  "GH #10040."
  (with-each-cp-store (g path role)
    (with-transaction ()
      (dolist (tag '("a" "b" "c")) (mark-deleted (%cp-find tag))))
    (is (equal '(() nil) (%cp-totals g)) "~A" *cp-kind*)
    (with-transaction () (%cp-new "d" 7))
    (is (equal '((("d" 7)) 7) (%cp-totals g)) "~A" *cp-kind*)))

(test a-key-yielded-twice-for-a-node-counts-once
  "With the value yielded last, after a commit and after a rebuild."
  (with-each-cp-store (g path role)
    (flet ((twice (who argument)
             (when (eq who :map)
               (yield (slot-value argument 'label) 90))
             nil)
           (right-p ()
             (and (equal '((("a" 1) ("b" 2) ("c" 3) ("d" 4)) 10)
                         (%cp-totals g))
                  (= 4 (length (getf (%cp-state g) :rows))))))
      (is (eq :ok (%cp-commit #'twice)))
      (is-true (right-p) "~A" *cp-kind*)
      (setf *cp-act* #'twice)
      (regenerate-view g 'cp-item 'cp-by-label)
      (setf *cp-act* nil)
      (is-true (right-p) "~A, rebuilt" *cp-kind*))))

(test what-is-stored-equals-a-rebuild
  "The totals after each of 300 random transactions, with a node created,
changed and deleted, and one changed and then deleted, among them; and
every index after the last."
  (loop for (order backend) in '((:lessp :skip-list) (:greaterp :skip-list)
                                 (:lessp :bplus-tree) (:greaterp :bplus-tree))
        do (let ((*cp-order* order))
             (with-cp-store (g path :backend backend)
               (let ((next (%bpt-numbers 7)) (wrong '()))
                 (dotimes (i 300)
                   (%cp-random-commit next i)
                   (unless (equal (%cp-scanned-totals g) (%cp-totals g))
                     (push i wrong)))
                 (is (null wrong) "~A ~A: ~D wrong, the first after ~A"
                     order backend (length wrong) (first (last wrong))))
               (let ((entries (%cp-entries g)))
                 (regenerate-view g 'cp-item 'cp-by-label)
                 (graph-db::regenerate-unique-indexes g)
                 (graph-db::regenerate-secondary-indexes g)
                 (graph-db::regenerate-spatial-indexes g)
                 (is (null (%cp-differences entries (%cp-entries g)))
                     "~A ~A" order backend))))))

(test a-node-changed-and-deleted-at-once-leaves-no-row
  "GH #10054."
  (with-each-cp-store (g path role)
    (with-transaction ()
      (let ((b (copy (%cp-find "b"))))
        (setf (slot-value b 'size) 9
              (slot-value b 'spot) (graph-db:make-point 60d0 50d0)
              (slot-value b 'label) "changed")
        (save b)
        (mark-deleted b)))
    (is (equal '(("a" 1) ("c" 3)) (%cp-by-key (getf (%cp-state g) :rows)))
        "~A" *cp-kind*)
    (is (equal '((("a" 1) ("c" 3)) 4) (%cp-totals g)) "~A" *cp-kind*)
    (loop for (name entries) in (%cp-entries g)
          when (eq :spatial (first (alexandria:ensure-list name)))
            do (is (= 2 (length (remove-duplicates
                                 (mapcar #'second (mapcar #'first entries))
                                 :test #'equalp)))
                   "~A" *cp-kind*))))

(defun %cp-within (seconds function)
  "What FUNCTION gives, called in a thread of its own, or :HANGS after
SECONDS: the thread is then left as it is, and so must its store be."
  (let* ((graph *graph*)
         (system graph-db::*system-directory*)
         (outcome :hangs)
         (thread (bt:make-thread
                  (lambda ()
                    (let ((*graph* graph)
                          (graph-db::*system-directory* system))
                      (setf outcome (funcall function))))
                  :name "commit-plan")))
    (loop repeat (* 20 seconds)
          while (bt:thread-alive-p thread)
          do (sleep 0.05))
    outcome))

(test a-view-function-that-never-returns-ends-by-a-time-limit
  "It gives up after 10 seconds here, so that a red run ends."
  #+ccl (skip "CCL does not end a thread's work by a limit there")
  #-ccl
  (with-cp-store (g path)
    (dolist (name '(:map :reduce))
      (let* ((before (%cp-state g))
             (start (get-internal-real-time))
             (outcome
               (%cp-within
                15
                (lambda ()
                  (handler-case
                      (bt:with-timeout (1)
                        (%cp-commit (lambda (who argument)
                                      (declare (ignore argument))
                                      (when (eq who name)
                                        (loop repeat 200 do (sleep 0.05)))
                                      nil)
                                    (lambda ()
                                      (%cp-new (string name) 4 "a"))))
                    (bt:timeout () :limit))))))
        (is (not (member outcome '(:ok :hangs))) "~A: ~A" name outcome)
        (is (> 6 (/ (- (get-internal-real-time) start)
                    internal-time-units-per-second))
            "~A" name)
        (is (equal before (%cp-state g)) "~A" name)))))

(test a-view-function-may-read-any-view
  "GH #10055.  Of its own type and of another, which it sees as they are
without its transaction."
  (dolist (name '(:map :reduce))
    (with-cp-store (g path)
      (with-transaction ()
        (make-cp-link :from (%cp-find "a") :to (%cp-find "b") :size 1))
      (flet ((seen ()
               (flet ((rows (type view)
                        (map-view (lambda (key id value)
                                    (declare (ignore id))
                                    (list key value))
                                  type view :graph g :collect-p t)))
                 (list (rows 'cp-item 'cp-by-label)
                       (rows 'cp-link 'cp-links)
                       (%cp-totals g)))))
        (let* ((before (seen))
               (others '())
               (outcome
                 (%cp-within
                  10
                  (lambda ()
                    (%cp-commit (lambda (who argument)
                                  (declare (ignore argument))
                                  (when (eq who name)
                                    (let ((now (seen)))
                                      (push (equal before now) others)))
                                  nil)
                                (lambda ()
                                  (make-cp-link :from (%cp-find "c")
                                                :to (%cp-new "d" 4 "a")
                                                :size 2)))))))
          (is (eq :ok outcome) "~A: ~A" name outcome)
          (is (and others (every #'identity others)) "~A: ~A" name others)
          (when (eq :hangs outcome)
            (setf g nil)
            (return))
          (is (equal '((("a" 5) ("b" 2) ("c" 3)) 10) (%cp-totals g))))))))

(test a-view-function-sees-its-transactions-nodes-and-edges
  (dolist (role '(:commit :memory))
    (with-cp-store (g path :role role)
      (let ((seen '()))
        (flet ((look (who argument)
                 (declare (ignore argument))
                 (when (eq who :map)
                   (push (list (%cp-by-key
                                (map-vertices
                                 (lambda (n)
                                   (list (slot-value n 'tag)
                                         (slot-value n 'size)))
                                 g :collect-p t :vertex-type 'cp-item))
                               (map-edges
                                (lambda (e)
                                  (slot-value (lookup-vertex (to e)) 'tag))
                                g :collect-p t :edge-type 'cp-link))
                         seen))
                 nil))
          (is (eq :ok (%cp-commit
                       #'look
                       (lambda ()
                         (let ((b (copy (%cp-find "b"))))
                           (setf (slot-value b 'size) 7)
                           (make-cp-link :from b :to (%cp-new "d" 4) :size 1)
                           (save b)
                           (mark-deleted (%cp-find "c"))))))))
        (is (<= 3 (length seen)))
        (is (equal '(((("a" 1) ("b" 7) ("d" 4)) ("d")))
                   (remove-duplicates seen :test #'equal))
            "~A" role)))))

(defun %cp-commit-under-lock (g mode)
  "Commit in a thread of its own while this one holds the lock of CP-ITEM's
views in MODE.  => how it stood after 0.3 seconds, the functions that it
had called by then, and how it ended."
  (let ((called '()) (outcome :running) (graph *graph*) thread)
    (flet ((hold ()
             (setf thread
                   (bt:make-thread
                    (lambda ()
                      (let ((*graph* graph))
                        (setf outcome
                              (%cp-commit (lambda (who argument)
                                            (declare (ignore argument))
                                            (pushnew who called)
                                            nil)))))
                    :name "commit-plan"))
             (loop repeat 200 until (member :map called) do (sleep 0.05))
             (sleep 0.3)
             (list outcome (copy-list called))))
      (destructuring-bind (stood by-then)
          (if (eq mode :read)
              (graph-db::with-read-locked-view-group ('cp-item g) (hold))
              (graph-db::with-write-locked-view-group ('cp-item g) (hold)))
        (bt:join-thread thread)
        (values stood by-then outcome)))))

(test a-commit-waits-for-the-lock-of-a-view
  "To read a total while another thread changes the view, and to store
while one reads it."
  (dolist (role '(:commit :memory))
    (with-cp-store (g path :role role)
      (multiple-value-bind (stood called outcome)
          (%cp-commit-under-lock g :write)
        (is (eq :running stood))
        (is (member :map called))
        (is (not (member :reduce called)))
        (is (eq :ok outcome)))
      (with-transaction () (mark-deleted (%cp-find "d")))
      (multiple-value-bind (stood called outcome)
          (%cp-commit-under-lock g :read)
        (is (eq :running stood))
        (is (member :reduce called))
        (is (eq :ok outcome)))
      (is (equal '(1 2 3 4) (getf (%cp-state g) :unique))))))

(test a-view-dropped-in-the-plan-is-passed-by
  (dolist (role '(:commit :memory))
    (with-cp-store (g path :role role)
      (is (eq :ok (%cp-commit (lambda (who argument)
                                (declare (ignore argument))
                                (when (eq who :map)
                                  (delete-view g 'cp-item 'cp-by-label))
                                nil))))
      (is (null (graph-db::lookup-view g 'cp-item 'cp-by-label)))
      (is (equal '(1 2 3 4) (getf (%cp-state g) :unique)))
      (is (eq :ok (%cp-commit nil :update))))))

(test a-view-newer-than-a-memory-graphs-image-is-made-by-its-open
  "The replay of the journal meets it before it has an index."
  (with-cp-store (g path :role :memory)
    (delete-view g 'cp-item 'cp-by-label)
    (graph-db::checkpoint-memory-graph g)
    (%cp-view)
    (is (eq :ok (%cp-commit nil)))
    ;; Not closed: as a kill leaves it.
    (setf g (%cp-open :memory path)
          *graph* g)
    (is (equal '((("a" 1) ("b" 2) ("c" 3) ("d" 4)) 10) (%cp-totals g)))))

(test a-view-dropped-after-the-plan-is-passed-by
  (dolist (role '(:commit :memory))
    (with-cp-store (g path :role role)
      (let ((dropped-p nil))
        (%cp-call-seeing-logs
         (lambda () (is (eq :ok (%cp-commit nil :create))))
         (lambda (octets place)
           (declare (ignore octets place))
           (unless dropped-p
             (delete-view g 'cp-item 'cp-by-label)
             (setf dropped-p t))))
        (is-true dropped-p))
      (is (null (graph-db::lookup-view g 'cp-item 'cp-by-label)))
      (is (equal '(1 2 3 4) (getf (%cp-state g) :unique)))
      (is (eq :ok (%cp-commit nil :update)))
      ;; The next open makes it again: it is declared in this image.
      (multiple-value-bind (state reopened)
          (%cp-reopened (shiftf g nil) role path)
        (declare (ignore state))
        (setf g reopened)
        (is (equal '((("a" 1) ("bb" 7) ("c" 3) ("d" 4)) 15)
                   (%cp-totals g))
            "~A" role)))))

;;; --- Other threads beside a commit ----------------------------------------

(defun %cp-scan-beside-commits (g where)
  "Begin a scan in another thread WHERE of a commit that changes the item
\"b\": in its :PLAN, or in its :WRITING before a node is stored.  Hold it at
that item, commit to it again and make twenty more.  => what the scan then
reads in it, its tag, size and label."
  (let* ((system graph-db::*system-directory*)
         (b (id (%cp-find "b")))
         (reached (bt:make-semaphore))
         (go-on (bt:make-semaphore))
         (seen nil)
         (thread nil))
    (labels ((scan ()
               (let ((*graph* g) (graph-db::*system-directory* system))
                 (handler-case
                     (map-vertices
                      (lambda (node)
                        (when (equalp b (id node))
                          (bt:signal-semaphore reached)
                          (bt:wait-on-semaphore go-on :timeout 20)
                          (setf seen (list (slot-value node 'tag)
                                           (slot-value node 'size)
                                           (slot-value node 'label)))))
                      g :vertex-type 'cp-item)
                   (error (c) (setf seen c)))))
             (begin ()
               (unless thread
                 ;; So that it reads the node, and not a copy in memory.
                 (clrhash (graph-db::cache g))
                 (setf thread (bt:make-thread #'scan :name "commit-plan"))
                 (bt:wait-on-semaphore reached :timeout 10)))
             (change (size act)
               (is (eq :ok (%cp-commit
                            act
                            (lambda ()
                              (let ((b (copy (%cp-find "b"))))
                                (setf (slot-value b 'size) size
                                      (slot-value b 'label)
                                      (princ-to-string size))
                                (save b))))))))
      (ecase where
        (:plan (change 10 (lambda (who argument)
                            (declare (ignore argument))
                            (when (eq who :map) (begin))
                            nil)))
        ;; The first call of the apply into another file: ECL does not
        ;; look up a function of the caller's own.
        (:writing (%af-call-swapping
                   'graph-db::prepare-count-pass
                   (lambda (old)
                     (lambda (&rest arguments)
                       (begin)
                       (apply old arguments)))
                   (lambda () (change 10 nil)))))
      (change 11 nil)
      (dotimes (i 20)
        (with-transaction () (%cp-new (format nil "~D" i) (+ 100 i))))
      (bt:signal-semaphore go-on)
      (when thread (bt:join-thread thread))
      seen)))

(test a-scan-begun-in-a-commit-keeps-what-it-reads
  "It read another node's data: what the commit replaced was freed by the
next one, as if no scan had begun before."
  (dolist (where '(:plan :writing))
    (with-cp-store (g path)
      (%cp-close g)
      (setf g (%cp-open :commit path)
            *graph* g)
      (is (equal '("b" 2 "b") (%cp-scan-beside-commits g where))
          "~A" where))))

(defun %cp-beside (function &optional (limit 0.5))
  "Call FUNCTION in another thread, and go on when it is done, when it holds
commits off, or after LIMIT seconds: it may wait for this thread.  => the
thread, whose value is FUNCTION's or an error."
  (let ((graph *graph*)
        (system graph-db::*system-directory*)
        (holding nil)
        (thread nil))
    (%af-call-swapping
     'graph-db::call-with-commits-held-off
     (lambda (old)
       (lambda (&rest arguments)
         (setf holding t)
         (apply old arguments)))
     (lambda ()
       (setf thread
             (bt:make-thread
              (lambda ()
                (let ((*graph* graph)
                      (graph-db::*system-directory* system))
                  (handler-case (funcall function)
                    (error (c) c))))
              :name "commit-plan"))
       (loop repeat (ceiling limit 0.05)
             while (bt:thread-alive-p thread)
             until holding
             do (sleep 0.05))
       (when holding
         (sleep 0.1))))
    thread))

(defun %cp-regenerate-spots (g)
  "Its places come from a method, which has no slot."
  (graph-db::regenerate-spatial-index g 'cp-item nil))

(test an-index-rebuilt-beside-a-commit-has-its-nodes
  "The plan names the index that a rebuild drops."
  (dolist (rebuild '(graph-db::regenerate-unique-indexes
                     graph-db::regenerate-secondary-indexes
                     graph-db::regenerate-spatial-indexes
                     %cp-regenerate-spots
                     graph-db::rebuild-count-indexes))
    (with-cp-store (g path)
      (let ((thread nil))
        (is (eq :ok (%cp-commit
                     (lambda (who argument)
                       (declare (ignore argument))
                       ;; After the plan has looked for the indexes.
                       (when (and (eq who :count) (not thread))
                         (setf thread
                               (%cp-beside (lambda () (funcall rebuild g))
                                           20)))
                       nil))))
        (is (not (typep (bt:join-thread thread) 'error)))
        (let ((entries (%cp-entries g)))
          (funcall rebuild g)
          (is (null (%cp-differences entries (%cp-entries g)))
              "~A" rebuild))))))

(defmacro with-cp-declaration ((name) &body body)
  "BODY, after which the index NAME, :INDEX, :UNIQUE or :COUNT, is no longer
declared."
  `(unwind-protect (progn ,@body)
     (ecase ,name
       (:index (undef-index cp-item :cp-graph :slots (label)))
       (:unique (undef-unique cp-item :cp-graph :slots (label size)))
       (:count (undef-count-index cp-item :cp-graph :slots (tag))))))

(defun %cp-declare (name)
  (ecase name
    (:index (graph-db:ensure-index 'cp-item 'label :cp-graph))
    (:unique (graph-db:ensure-unique 'cp-item '(label size) :cp-graph))
    (:count (def-count-index cp-item (tag) :cp-graph))))

(defun %cp-declared-holds-p (name g)
  "Does the index NAME know the items \"a\" and \"d\"?"
  (ecase name
    (:index (loop for tag in '("a" "d")
                  always (equal (list tag)
                                (%cp-tags (index-lookup g 'cp-item 'label
                                                        tag)))))
    (:unique (loop for (tag size) in '(("a" 1) ("d" 4))
                   always (typep (%cp-commit nil (lambda ()
                                                   (%cp-new "x" size tag)))
                                 'unique-constraint-violation)))
    (:count (loop for tag in '("a" "d")
                  always (eql 1 (count-index-lookup g 'cp-item 'tag tag))))))

(test an-index-declared-beside-a-commit-has-its-nodes
  "Declared while the commit's functions run, and a commit made between the
declaration and the build."
  (dolist (name '(:index :unique :count))
    (with-cp-declaration (name)
      (with-cp-store (g path)
        (let ((thread nil))
          (is (eq :ok (%cp-commit
                       (lambda (who argument)
                         (declare (ignore argument))
                         ;; After the plan has looked for the indexes.
                         (when (and (eq who :count) (not thread))
                           (setf thread
                                 (%cp-beside (lambda () (%cp-declare name))
                                             20)))
                         nil))))
          (is (not (typep (bt:join-thread thread) 'error)))
          (is-true (%cp-declared-holds-p name g) "~A, in a commit" name))))
    #+ecl (skip "ECL does not look up a function of the caller's own file")
    #-ecl
    (with-cp-declaration (name)
      (with-cp-store (g path)
        (let ((thread nil))
          (%af-call-swapping
           (ecase name
             (:index 'graph-db::register-index-spec)
             (:unique 'graph-db::register-unique-tuple-spec)
             (:count 'graph-db::register-count-index-spec))
           (lambda (old)
             (lambda (&rest arguments)
               (multiple-value-prog1 (apply old arguments)
                 (setf thread (%cp-beside (lambda () (%cp-commit nil)))))))
           (lambda () (%cp-declare name)))
          (is (eq :ok (bt:join-thread thread)))
          (is-true (%cp-declared-holds-p name g)
                   "~A, and a commit between" name))))))
