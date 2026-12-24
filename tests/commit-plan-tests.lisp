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
=> :OK, or the type of the error."
  (unwind-protect
       (handler-case
           (with-transaction ()
             (if (functionp write) (funcall write) (%cp-write write))
             (setf *cp-act* act)
             :ok)
         (error (c) (type-of c)))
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
      (and (eq 'cp-error
               (%cp-commit (lambda (who argument)
                             (declare (ignore argument))
                             (when (and (eq who name) (= call (incf n)))
                               (error 'cp-error)))
                           write))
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
  '(:map :reduce :index :unique :count :current-p :geometry)
  "The functions in which an error still breaks a commit.")

(test an-error-in-application-code-still-breaks-these
  "GH #10043.  One that is mended fails here until it is off the list."
  (dolist (role '(:commit :memory :peer))
    (is (equal *cp-broken*
               (remove-duplicates (mapcar #'first (%cp-broken :role role))))
        "~A" role)))
