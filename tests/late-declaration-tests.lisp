;;;; tests/late-declaration-tests.lisp -- an index declared on a type whose
;;;; nodes are already stored, while the store's sidecar for that kind of
;;;; index exists: the open must build it from the stored nodes (GH #601's
;;;; audit of #599 and #600's twins).  :UNIQUE and :INDEX slots are in
;;;; unique-constraint-tests.lisp and index-tests.lisp, views in
;;;; view-tests.lisp (#402).

(in-package #:graph-db/test)

(defparameter *ld-graph-name* :graph-db-late-test)

(eval-when (:load-toplevel :execute)
  (setf (gethash *ld-graph-name* graph-db::*schema-node-metadata*) nil))

;; Anchors: one indexed slot of each kind from the start, so that a stored
;; node of each leaves the store with that kind's sidecar.
(def-vertex ld-anchor-place () ((spot :type geometry :index t))
  :graph-db-late-test)
(def-vertex ld-anchor-doc () ((embedding :vector-index t))
  :graph-db-late-test)
(def-vertex ld-anchor-tag () ((label :initarg :label :accessor ld-label))
  :graph-db-late-test)
(def-count-index ld-anchor-tag (label) :graph-db-late-test)

(def-suite late-declaration-suite
  :description "An index declared after its type's nodes were stored."
  :in graph-db-suite)

(in-suite late-declaration-suite)

(defun %ld-name (prefix)
  (intern (symbol-name (gensym prefix)) :graph-db/test))

(defun %ld-make (name &rest initargs)
  (apply (intern (format nil "MAKE-~A" (symbol-name name)) :graph-db/test)
         initargs))

(defun %ld-vector (a b)
  (make-array 4 :element-type 'single-float
                :initial-contents (list a b 0.5 0.25)))

(defun %ld-open (path memory &optional lazy)
  (if memory
      (graph-db::open-memory-graph *ld-graph-name* path :lazy lazy)
      (open-graph *ld-graph-name* path :buffer-pool-size 1000)))

(defmacro %ld-with-late ((g dir &key memory lazy)
                         (define-before define-after) store &body body)
  "Define the type by DEFINE-BEFORE, run STORE in a new store at DIR (a
memory graph with MEMORY, a lazy one with LAZY too) and close it, define
it by DEFINE-AFTER, then run BODY with G the store opened again."
  `(with-temp-directory (,dir)
     (let ((path (namestring ,dir)))
       ,define-before
       (let ((,g (if ,memory
                     (graph-db::make-memory-graph *ld-graph-name* path
                                                  :lazy ,lazy)
                     (make-graph *ld-graph-name* path
                                 :buffer-pool-size 1000))))
         (let ((*graph* ,g)) ,store)
         (close-graph ,g :snapshot-p ,memory))
       ,define-after
       (let ((,g (%ld-open path ,memory ,lazy)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defmacro %ld-recording-regenerates ((built) &body body)
  "Run BODY with (BUILT) the owners of the spatial indexes an open built,
latest first; (SETF (BUILT) NIL) forgets them."
  (let ((log (gensym "LOG")) (original (gensym "ORIGINAL")))
    `(let ((,log (list nil))
           (,original (fdefinition 'graph-db::regenerate-spatial-index)))
       (setf (fdefinition 'graph-db::regenerate-spatial-index)
             (lambda (g owner slot) (push owner (first ,log))
               (funcall ,original g owner slot)))
       (unwind-protect
            (flet ((,built () (first ,log))
                   ((setf ,built) (v) (setf (first ,log) v)))
              ,@body)
         (setf (fdefinition 'graph-db::regenerate-spatial-index)
               ,original)))))

(test a-geometry-slot-made-an-index-is-built-at-open
  "A geometry slot made :INDEX T on a type whose nodes are stored, in a
store with a spatial sidecar: a spatial query finds the stored node."
  (let ((name (%ld-name "LD-PLACE-")))
    (%ld-with-late (g dir)
        ((eval `(def-vertex ,name () ((spot :type geometry))
                  :graph-db-late-test))
         (eval `(def-vertex ,name () ((spot :type geometry :index t))
                  :graph-db-late-test)))
        (with-transaction ()
          (make-ld-anchor-place :spot (make-point 30.5d0 50.4d0))
          (%ld-make name :spot (make-point 30.5d0 50.4d0)))
      (is (probe-file (graph-db::spatial-indexes-root-file
                       (namestring dir))))
      (is (= 1 (length (find-nodes-near name 50.4d0 30.5d0 100)))
          "the stored node is in the new spatial index"))))

(test a-geometry-slot-made-an-index-in-memory-is-built-at-open
  "The same on a memory graph whose image carries its spatial indexes."
  (let ((name (%ld-name "LD-MPLACE-")))
    (%ld-with-late (g dir :memory t)
        ((eval `(def-vertex ,name () ((spot :type geometry))
                  :graph-db-late-test))
         (eval `(def-vertex ,name () ((spot :type geometry :index t))
                  :graph-db-late-test)))
        (with-transaction ()
          (make-ld-anchor-place :spot (make-point 30.5d0 50.4d0))
          (%ld-make name :spot (make-point 30.5d0 50.4d0)))
      (is (= 1 (length (find-nodes-near name 50.4d0 30.5d0 100)))
          "the stored node is in the new spatial index"))))

(test a-geometry-slot-on-an-edge-made-an-index-is-built-at-open
  "The same for a geometry slot of an edge type."
  (let ((name (%ld-name "LD-ROUTE-")))
    (%ld-with-late (g dir)
        ((eval `(def-edge ,name () ((spot :type geometry))
                  :graph-db-late-test))
         (eval `(def-edge ,name () ((spot :type geometry :index t))
                  :graph-db-late-test)))
        (with-transaction ()
          (%ld-make name
                    :from (make-ld-anchor-place
                           :spot (make-point 10.0d0 10.0d0))
                    :to (make-ld-anchor-place
                         :spot (make-point 11.0d0 11.0d0))
                    :spot (make-point 30.5d0 50.4d0)))
      (is (= 1 (length (find-nodes-near name 50.4d0 30.5d0 100)))
          "the stored edge is in the new spatial index"))))

(test an-open-scans-no-owner-without-a-stored-node
  "A declared spatial index whose owner has no stored node is not built
at the open: the owner costs a type-index read."
  (let ((name (%ld-name "LD-EMPTY-")))
    (%ld-recording-regenerates (built)
      (%ld-with-late (g dir)
          ((eval `(def-vertex ,name () ((spot :type geometry :index t))
                    :graph-db-late-test))
           nil)
          (with-transaction ()
            (make-ld-anchor-place :spot (make-point 30.5d0 50.4d0)))
        (is (null (built)) "no spatial index was built at the open")))))

(test a-spatial-index-whose-nodes-hold-no-geometry-is-made-once
  "An owner whose stored nodes hold no geometry yet gets an empty index at
the first open, so the next open restores it and scans nothing."
  (let ((name (%ld-name "LD-BARE-")))
    (%ld-recording-regenerates (built)
      (%ld-with-late (g dir)
          ((eval `(def-vertex ,name () ((spot :type geometry))
                    :graph-db-late-test))
           (eval `(def-vertex ,name () ((spot :type geometry :index t))
                    :graph-db-late-test)))
          (with-transaction ()
            (make-ld-anchor-place :spot (make-point 30.5d0 50.4d0))
            (%ld-make name))
        (is (member name (built)) "the first open scanned the owner")
        (is (find name (getf (cl-store:restore
                              (graph-db::spatial-indexes-root-file path))
                             :indexes)
                  :key #'first)
            "the empty index's root is in the sidecar before the close")
        (close-graph g :snapshot-p nil)
        (setf (built) nil)
        (let ((g2 (%ld-open path nil)))
          (unwind-protect
               (is (null (built)) "the next open restored it, no scan")
            (ignore-errors (close-graph g2 :snapshot-p nil))))))))

(test a-memory-spatial-index-whose-nodes-hold-no-geometry-is-made-once
  "The same on a memory graph: the next open restores the empty index
from the image and rebuilds no spatial index."
  (let ((name (%ld-name "LD-MBARE-"))
        (rebuilds 0)
        (original (fdefinition
                   'graph-db::%rebuild-memory-spatial-indexes-from-nodes)))
    (setf (fdefinition 'graph-db::%rebuild-memory-spatial-indexes-from-nodes)
          (lambda (g) (incf rebuilds) (funcall original g)))
    (unwind-protect
         (%ld-with-late (g dir :memory t)
             ((eval `(def-vertex ,name () ((spot :type geometry))
                       :graph-db-late-test))
              (eval `(def-vertex ,name () ((spot :type geometry :index t))
                       :graph-db-late-test)))
             (with-transaction ()
               (make-ld-anchor-place :spot (make-point 30.5d0 50.4d0))
               (%ld-make name))
           (is (= 1 rebuilds) "the first open rebuilt from the nodes")
           (close-graph g :snapshot-p t)
           (let ((g2 (%ld-open path t)))
             (unwind-protect
                  (is (= 1 rebuilds) "the next open rebuilt nothing")
               (ignore-errors (close-graph g2 :snapshot-p nil)))))
      (setf (fdefinition 'graph-db::%rebuild-memory-spatial-indexes-from-nodes)
            original))))

(test a-geometry-slot-made-an-index-on-a-lazy-graph-is-built-at-open
  "The same on a lazy memory graph."
  (let ((name (%ld-name "LD-LPLACE-")))
    (%ld-with-late (g dir :memory t :lazy t)
        ((eval `(def-vertex ,name () ((spot :type geometry))
                  :graph-db-late-test))
         (eval `(def-vertex ,name () ((spot :type geometry :index t))
                  :graph-db-late-test)))
        (with-transaction ()
          (make-ld-anchor-place :spot (make-point 30.5d0 50.4d0))
          (%ld-make name :spot (make-point 30.5d0 50.4d0)))
      (is (= 1 (length (find-nodes-near name 50.4d0 30.5d0 100)))
          "the stored node is in the new spatial index"))))

(test a-slot-made-unique-on-a-lazy-graph-is-built-at-open
  "A :UNIQUE slot made late on a lazy memory graph whose image carries its
unique indexes is built from the stored nodes (GH #599's lazy twin)."
  (let ((name (%ld-name "LD-LUNIQ-")))
    (%ld-with-late (g dir :memory t :lazy t)
        ((eval `(def-vertex ,name () ((code :initarg :code))
                  :graph-db-late-test))
         (eval `(def-vertex ,name () ((code :initarg :code :unique t))
                  :graph-db-late-test)))
        (with-transaction ()
          (make-ld-anchor-tag :label "a")
          (%ld-make name :code "c1"))
      (is-true (unique-lookup g name 'code "c1")
               "the stored node holds its value under the new constraint")
      (signals unique-constraint-violation
        (with-transaction () (%ld-make name :code "c1"))))))

(test a-slot-made-a-vector-index-is-built-at-open
  "A slot made :VECTOR-INDEX T on a type whose nodes are stored, in a
store with another vector segment: a search finds the stored node."
  (let ((name (%ld-name "LD-DOC-")))
    (%ld-with-late (g dir)
        ((eval `(def-vertex ,name () ((embedding))
                  :graph-db-late-test))
         (eval `(def-vertex ,name () ((embedding :vector-index t))
                  :graph-db-late-test)))
        (with-transaction ()
          (make-ld-anchor-doc :embedding (%ld-vector 1.0 0.0))
          (%ld-make name :embedding (%ld-vector 0.0 1.0)))
      (is (= 1 (length (vector-search g name 'embedding
                                      (%ld-vector 0.0 1.0) 5)))
          "the stored node is in the new segment"))))

(test a-count-index-declared-late-is-built-at-open
  "A DEF-COUNT-INDEX declared on a type whose nodes are stored, in a
store with another count index: the count includes the stored nodes."
  (let ((name (%ld-name "LD-TAG-")))
    (%ld-with-late (g dir)
        ((eval `(def-vertex ,name () ((label :initarg :label))
                  :graph-db-late-test))
         (eval `(def-count-index ,name (label) :graph-db-late-test)))
        (with-transaction ()
          (make-ld-anchor-tag :label "a")
          (%ld-make name :label "b")
          (%ld-make name :label "b"))
      (is (probe-file (graph-db::count-index-root-file (namestring dir))))
      (is (= 2 (count-index-lookup g name 'label "b"))
          "the stored nodes are counted"))))
