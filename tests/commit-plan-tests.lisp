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
its own name and its argument.  What it gives a canonicalizer, unless NIL,
is the key.  Set, not bound: a commit may run in a thread of its own.")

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
   (spot :type graph-db:geometry))
  :cp-graph)

(def-index cp-item size :cp-graph :canonicalize cp-index-key)
(def-unique cp-item (tag) :cp-graph :canonicalize cp-unique-key)
(def-count-index cp-item (label) :cp-graph
  :name cp-labels :current-p cp-current-p :canonicalize cp-count-key)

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

(defun %cp-fill ()
  "The view and three items, in the new store *GRAPH*."
  (def-view cp-by-label :lessp (cp-item :cp-graph)
    (:map (lambda (n)
            (%cp-called :map n)
            (yield (slot-value n 'label) (slot-value n 'size))))
    (:reduce (lambda (keys values)
               (%cp-called :reduce keys)
               (reduce #'+ values))))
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

(defparameter *cp-broken*
  '(:map :reduce)
  "The functions in which an error still breaks a commit.")

(test an-error-in-application-code-still-breaks-these
  "GH #10043.  One that is mended fails here until it is off the list."
  (dolist (role '(:commit :memory :peer))
    (is (equal *cp-broken*
               (remove-duplicates (mapcar #'first (%cp-broken :role role))))
        "~A" role)))

;;; --- Keys that no index can hold ------------------------------------------

(defun %cp-as-key (name key)
  "An act: the canonicalizer NAME gives KEY."
  (lambda (who argument)
    (declare (ignore argument))
    (when (eq who name) key)))

(defun %cp-unordered-keys ()
  (list* (make-hash-table) #c(1 2)
         (list 1 (make-hash-table)) (vector 1 (list "x" (make-hash-table)))
         #+sbcl (let ((nan (sb-kernel:make-double-float #x7FF80000 0)))
                  (list nan (list "x" nan)))
         #-sbcl '()))

(defun %cp-refused-p (condition reason)
  (and (typep condition 'index-entry-error)
       (eq reason (index-entry-error-reason condition))
       (search "Nothing was changed" (princ-to-string condition))
       t))

(test a-key-with-no-order-refuses-the-commit
  (loop for (role name) in '((:commit :index) (:commit :unique)
                             (:memory :index))
        do (with-cp-store (g path :role role)
             (let ((before (%cp-state g)))
               (dolist (key (%cp-unordered-keys))
                 (is-true (%cp-refused-p
                           (%cp-commit (%cp-as-key name key)) :no-order)
                          "~A ~A ~S" role name key)
                 (is (equal before (%cp-state g))
                     "~A ~A ~S" role name key))))))

(test a-key-that-cannot-be-stored-refuses-the-commit
  "A bit vector has an order, and a memory graph takes one."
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
    (loop for (name most) in '((:index 2008) (:unique 2004)) do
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
is to be put in its place."
  (%af-call-swapping
   'graph-db::%posix-rename
   (lambda (old)
     (lambda (from to)
       (when (search ".txn" (namestring to))
         (funcall see (%rl-octets from) to))
       (funcall old from to)))
   function))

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
          (%cs-write-file octets place)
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

;;; --- A commit and its replay ----------------------------------------------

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
                     (setf (slot-value new 'size) size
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
  "Apply the log file NAME of OCTETS as an open does the one a kill left."
  (let ((place (merge-pathnames
                name (graph-db::persistent-transaction-directory g))))
    (%cs-write-file octets place)
    (graph-db::%recover-transaction-file g place t)))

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
