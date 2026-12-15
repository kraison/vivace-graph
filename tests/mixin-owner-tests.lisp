;;;; tests/mixin-owner-tests.lisp -- an index, a unique constraint or a
;;;; count index whose owner is a mix-in: a NODE-CLASS that is neither
;;;; a vertex nor an edge, inherited by classes of both kinds.  Declared
;;;; after its nodes exist, its build must find them (GH #631).

(in-package #:graph-db/test)

(defparameter *mo-graph-name* :graph-db-mixin-owner-test)

(eval-when (:load-toplevel :execute)
  (setf (gethash *mo-graph-name* graph-db::*schema-node-metadata*) nil))

(def-vertex mo-anchor () ((mo-name :initarg :mo-name))
  :graph-db-mixin-owner-test)

(def-suite mixin-owner-suite
  :description "Declarations owned by a mix-in over vertices and edges."
  :in graph-db-suite)

(in-suite mixin-owner-suite)

(defun %mo-name (prefix)
  (intern (symbol-name (gensym prefix)) :graph-db/test))

(defun %mo-make (name &rest initargs)
  (apply (intern (format nil "MAKE-~A" (symbol-name name)) :graph-db/test)
         initargs))

(defstruct mo-family mixin vertex edge)

(defun %mo-define ()
  "A fresh mix-in with one slot, MO-TAG, and a vertex class and an
edge class that inherit it.  => an MO-FAMILY."
  (let ((mixin (%mo-name "MO-MIX"))
        (vertex (%mo-name "MO-V"))
        (edge (%mo-name "MO-E")))
    (eval `(progn
             (defclass ,mixin ()
               ((mo-tag :initarg :mo-tag :accessor mo-tag))
               (:metaclass graph-db::node-class))
             (def-vertex ,vertex (,mixin) () :graph-db-mixin-owner-test)
             (def-edge ,edge (,mixin) () :graph-db-mixin-owner-test)))
    (make-mo-family :mixin mixin :vertex vertex :edge edge)))

(defun %mo-store (family kinds tag)
  "One node of each of KINDS (:VERTEX, :EDGE) tagged TAG, in *GRAPH*."
  (with-transaction ()
    (when (member :vertex kinds)
      (%mo-make (mo-family-vertex family) :mo-tag tag))
    (when (member :edge kinds)
      (let ((a (make-mo-anchor :mo-name "a"))
            (b (make-mo-anchor :mo-name "b")))
        (%mo-make (mo-family-edge family) :from a :to b :mo-tag tag)))))

(defun %mo-kinds (family nodes)
  "Which of FAMILY's two classes NODES are, sorted."
  (sort (loop for n in nodes
              collect (cond ((typep n (mo-family-vertex family)) :vertex)
                            ((typep n (mo-family-edge family)) :edge)
                            (t :other)))
        #'string<))

(defmacro %mo-with-store ((g dir) &body body)
  `(with-temp-directory (,dir)
     (let ((,g (make-graph *mo-graph-name* (namestring ,dir)
                           :buffer-pool-size 1000)))
       (unwind-protect (let ((*graph* ,g)) ,@body)
         (ignore-errors (close-graph ,g :snapshot-p nil))
         (collect-garbage)))))

(defmacro %mo-reopened ((g dir) &body body)
  "Close G and run BODY with G the store at DIR opened again."
  `(progn
     (close-graph ,g :snapshot-p nil)
     (setf ,g (open-graph *mo-graph-name* (namestring ,dir)
                          :buffer-pool-size 1000))
     (let ((*graph* ,g)) ,@body)))

(defparameter *mo-kind-sets* '((:vertex) (:edge) (:vertex :edge)))

;;; --- declared while the store is open and holds the nodes ------------------

(test a-late-index-on-a-mixin-finds-its-nodes
  "DEF-INDEX on a mix-in after a vertex, an edge, or both inheriting
it were stored: the lookup through the mix-in finds each, at once and
after a close and an open (GH #631)."
  (dolist (kinds *mo-kind-sets*)
    (let ((f (%mo-define)))
      (%mo-with-store (g dir)
        (%mo-store f kinds "x")
        (eval `(def-index ,(mo-family-mixin f) (mo-tag)
                 :graph-db-mixin-owner-test :name ,(%mo-name "MO-IX")))
        (flet ((found ()
                 (%mo-kinds f (index-lookup g (mo-family-mixin f)
                                            '(mo-tag) "x"))))
          (is (equal (sort (copy-list kinds) #'string<) (found)))
          (%mo-reopened (g dir)
            (is (equal (sort (copy-list kinds) #'string<) (found)))))))))

(test ensure-index-on-a-mixin-finds-its-nodes
  "The run-time twin, ENSURE-INDEX, by the same build (GH #631)."
  (let ((f (%mo-define)))
    (%mo-with-store (g dir)
      (%mo-store f '(:vertex :edge) "x")
      (graph-db:ensure-index (mo-family-mixin f) '(mo-tag)
                             :graph-db-mixin-owner-test
                             :name (%mo-name "MO-IX"))
      (is (equal '(:edge :vertex)
                 (%mo-kinds f (index-lookup g (mo-family-mixin f)
                                            '(mo-tag) "x")))))))

(test a-late-count-index-on-a-mixin-counts-its-nodes
  "DEF-COUNT-INDEX on a mix-in after its nodes were stored counts
them, at once and after a close and an open (GH #631)."
  (dolist (kinds *mo-kind-sets*)
    (let ((f (%mo-define)))
      (%mo-with-store (g dir)
        (%mo-store f kinds "x")
        (eval `(def-count-index ,(mo-family-mixin f) (mo-tag)
                 :graph-db-mixin-owner-test :name ,(%mo-name "MO-CX")))
        (flet ((counted ()
                 (values (count-index-lookup g (mo-family-mixin f)
                                             '(mo-tag) "x"))))
          (is (= (length kinds) (counted)))
          (%mo-reopened (g dir)
            (is (= (length kinds) (counted)))))))))

(test a-late-unique-on-a-mixin-holds-its-nodes
  "DEF-UNIQUE on a mix-in after one node was stored: a second node of
either kind with the same tuple is refused, at once and after a close
and an open (GH #631)."
  (dolist (kinds '((:vertex) (:edge)))
    (let ((f (%mo-define)))
      (%mo-with-store (g dir)
        (%mo-store f kinds "x")
        (eval `(def-unique ,(mo-family-mixin f) (mo-tag)
                 :graph-db-mixin-owner-test :name ,(%mo-name "MO-UX")))
        (dolist (second '((:vertex) (:edge)))
          (signals unique-constraint-violation
            (%mo-store f second "x")))
        (%mo-reopened (g dir)
          (dolist (second '((:vertex) (:edge)))
            (signals unique-constraint-violation
              (%mo-store f second "x"))))))))

(test a-late-strict-unique-on-a-mixin-sees-a-stored-duplicate
  "A vertex and an edge stored with one tuple: DEF-UNIQUE declared on
their mix-in afterwards signals for the duplicate, as it does for an
owner that is a node type (GH #631)."
  (let ((f (%mo-define)))
    (%mo-with-store (g dir)
      (%mo-store f '(:vertex :edge) "x")
      (signals unique-constraint-violation
        (graph-db:ensure-unique (mo-family-mixin f) '(mo-tag)
                                :graph-db-mixin-owner-test
                                :name (%mo-name "MO-UX"))))))

;;; --- declared while the store is closed, built at the open -----------------

(test an-index-on-a-mixin-declared-before-an-open-is-built-by-it
  "The open path: the nodes are stored, the store closed, the index,
the count index and the unique constraint declared on the mix-in, and
the store opened.  Each holds both nodes (GH #631)."
  (let ((f (%mo-define)))
    (with-temp-directory (dir)
      (let ((g (make-graph *mo-graph-name* (namestring dir)
                           :buffer-pool-size 1000)))
        (let ((*graph* g)) (%mo-store f '(:vertex) "x"))
        (let ((*graph* g)) (%mo-store f '(:edge) "y"))
        (close-graph g :snapshot-p nil))
      (eval `(progn
               (def-index ,(mo-family-mixin f) (mo-tag)
                 :graph-db-mixin-owner-test :name ,(%mo-name "MO-IX"))
               (def-count-index ,(mo-family-mixin f) (mo-tag)
                 :graph-db-mixin-owner-test :name ,(%mo-name "MO-CX"))
               (def-unique ,(mo-family-mixin f) (mo-tag)
                 :graph-db-mixin-owner-test :name ,(%mo-name "MO-UX"))))
      (let ((g (open-graph *mo-graph-name* (namestring dir)
                           :buffer-pool-size 1000)))
        (unwind-protect
             (let ((*graph* g) (m (mo-family-mixin f)))
               (is (equal '(:vertex)
                          (%mo-kinds f (index-lookup g m '(mo-tag) "x"))))
               (is (equal '(:edge)
                          (%mo-kinds f (index-lookup g m '(mo-tag) "y"))))
               ;; Bound first: IS reads a VALUES form as a list.
               (let ((n (count-index-lookup g m '(mo-tag) "y")))
                 (is (= 1 n)))
               (signals unique-constraint-violation
                 (%mo-store f '(:vertex) "y"))
               (signals unique-constraint-violation
                 (%mo-store f '(:edge) "x")))
          (ignore-errors (close-graph g :snapshot-p nil))
          (collect-garbage))))))

;;; --- an edge a walk hides is still in a built index ------------------------

(test rebuilt-index-keeps-an-edge-the-walk-hides
  "An edge whose end vertex is deleted is hidden from every adjacency
read, but commit maintenance keeps it in its indexes.  An index built
by scan must agree with one maintained at commit: declared late, and
rebuilt at an open that finds no sidecar (GH #630, design 5.9)."
  (let ((f (%mo-define)))
    (%mo-with-store (g dir)
      (eval `(def-index ,(mo-family-edge f) (mo-tag)
               :graph-db-mixin-owner-test :name ,(%mo-name "MO-LIVE")))
      (let (end)
        (with-transaction ()
          (let ((a (make-mo-anchor :mo-name "a")))
            (setf end (make-mo-anchor :mo-name "b"))
            (%mo-make (mo-family-edge f) :from a :to end :mo-tag "x")))
        (with-transaction ()
          (mark-deleted (lookup-vertex (id end) :graph g))))
      (flet ((found (owner)
               (length (index-lookup g owner '(mo-tag) "x"))))
        ;; Maintained at commit: the edge is there, its end gone.
        (is (= 1 (found (mo-family-edge f))))
        (is (null (map-edges #'identity g :collect-p t
                             :edge-type (mo-family-edge f))))
        ;; Built by scan, late, on the mix-in.
        (eval `(def-index ,(mo-family-mixin f) (mo-tag)
                 :graph-db-mixin-owner-test :name ,(%mo-name "MO-LATE")))
        (is (= 1 (found (mo-family-mixin f))))
        ;; Rebuilt at an open with no sidecar.
        (close-graph g :snapshot-p nil)
        (delete-file (merge-pathnames "secondary-indexes.dat" dir))
        (setf g (open-graph *mo-graph-name* (namestring dir)
                            :buffer-pool-size 1000))
        (is (= 1 (found (mo-family-edge f))))
        (is (= 1 (found (mo-family-mixin f))))))))

;;; --- the value-constraint audit ---------------------------------------------

(test the-value-constraint-audit-reads-edges
  "CHECK-VALUE-CONSTRAINTS reports an edge that violates a constraint
declared after it was stored, as it reports a vertex (GH #630, design
5.7)."
  (let ((f (%mo-define)))
    (%mo-with-store (g dir)
      (declare (ignorable dir))
      (%mo-store f '(:vertex :edge) "bad")
      (eval `(def-value-constraint ,(mo-family-mixin f) mo-tag
               :graph-db-mixin-owner-test
               :one-of '("good") :name ,(%mo-name "MO-VC")))
      (multiple-value-bind (violations checked)
          (check-value-constraints g)
        (is (= 2 (length violations)))
        ;; Two anchors, one vertex, one edge.
        (is (= 4 checked))))))

(test the-value-constraint-audit-skips-a-deleted-edge
  "The audit reads edges past the liveness test, and still leaves a
deleted one out (GH #630, design 5.7)."
  (let ((f (%mo-define)))
    (%mo-with-store (g dir)
      (declare (ignorable dir))
      (%mo-store f '(:edge) "bad")
      (with-transaction ()
        (mark-deleted
         (first (map-edges #'identity g :collect-p t
                           :edge-type (mo-family-edge f)))))
      (eval `(def-value-constraint ,(mo-family-mixin f) mo-tag
               :graph-db-mixin-owner-test
               :one-of '("good") :name ,(%mo-name "MO-VC-DEL")))
      (multiple-value-bind (violations checked)
          (check-value-constraints g)
        (is (null violations))
        ;; The two anchors.
        (is (= 2 checked))))))

;;; --- a read through a mix-in nothing has finalized ----------------------

(test a-read-through-a-mixin-with-no-index-built-yet
  "A mix-in from a bare DEFCLASS is not finalized until something asks
for its precedence list.  A read through it must not be the first to
find that out: declared and empty it answers nothing, and undeclared
it is the caller's error, as for a node type (GH #631)."
  (let ((f (%mo-define)) (other (%mo-define)))
    (%mo-with-store (g dir)
      (declare (ignorable dir))
      ;; Another index exists, so the store's registry is not empty.
      (eval `(def-index mo-anchor (mo-name) :graph-db-mixin-owner-test
               :name ,(%mo-name "MO-ANCHOR")))
      (with-transaction () (make-mo-anchor :mo-name "a"))
      (eval `(progn
               (def-index ,(mo-family-mixin f) (mo-tag)
                 :graph-db-mixin-owner-test :name ,(%mo-name "MO-IX"))
               (def-count-index ,(mo-family-mixin f) (mo-tag)
                 :graph-db-mixin-owner-test :name ,(%mo-name "MO-CX"))))
      (is (null (index-lookup g (mo-family-mixin f) '(mo-tag) "x")))
      (let ((n (count-index-lookup g (mo-family-mixin f) '(mo-tag) "x")))
        (is (= 0 n)))
      (signals graph-db:query-precondition-error
        (index-lookup g (mo-family-mixin other) '(mo-tag) "x")))))
