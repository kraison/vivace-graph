;;;; tests/bplus-recovery-tests.lisp -- a B+ tree a killed process was
;;;; writing (GH #528): the open does not use it, and rebuilds the
;;;; index it backs from the nodes.  One class carries every kind of
;;;; index, on the B+ tree backend.

(in-package #:graph-db/test)

(def-suite bplus-recovery-suite
  :description "An open over a B+ tree whose write was interrupted."
  :in graph-db-suite)

(in-suite bplus-recovery-suite)

(def-vertex br-place ()
  ((code :type string :unique t)
   (kind :type string :index t)
   (spot :type geometry :index t))
  :br-graph)

(def-count-index br-place (kind) :br-graph :name br-kind-count)

(defun %br-make (path)
  (make-graph :br-graph path :buffer-pool-size 1000
                             :index-backend :bplus-tree
                             :spatial-index-backend :bplus-tree))

(defun %br-open (path)
  (open-graph :br-graph path :buffer-pool-size 1000
                             :index-backend :bplus-tree
                             :spatial-index-backend :bplus-tree))

(defun %br-tree (g kind)
  "The B+ tree behind G's index of KIND on BR-PLACE."
  (flet ((the-one (table accessor)
           (let ((found '()))
             (maphash (lambda (k index)
                        (when (eq (car k) 'br-place)
                          (push (funcall accessor index) found)))
                      table)
             (assert (= 1 (length found)))
             (first found))))
    (let ((tree
            (ecase kind
              (:unique (the-one (graph-db::unique-indexes g)
                                #'graph-db::unique-index-skip-list))
              (:ordered (the-one (graph-db::secondary-indexes g)
                                 #'graph-db::slot-index-skip-list))
              (:view (graph-db::view-skip-list
                      (graph-db::lookup-view g 'br-place 'br-by-kind)))
              (:spatial (the-one (graph-db::spatial-indexes g)
                                 #'graph-db::spatial-index-skip-list))
              (:count (graph-db::count-index-skip-list
                       (graph-db::%require-count-index g 'br-place
                                                       'kind))))))
      (assert (typep tree 'graph-db::bplus-tree) ()
              "the ~S index is not on a B+ tree" kind)
      tree)))

(defun %br-mark (tree)
  "Set TREE's writing mark, as a process killed inside a write leaves
it."
  (graph-db::set-byte (graph-db::%bpt-heap tree)
                      (+ (graph-db::%bpt-address tree)
                         graph-db::+bpt-h-writing-offset+)
                      1))

(defun %br-empty-and-mark (tree)
  "Take every entry out of TREE and leave it marked: read as it
stands, it answers nothing."
  (let ((keys (bpt-cursor-keys (graph-db::make-cursor tree))))
    (assert keys)
    (dolist (key keys)
      (remove-from-skip-list tree key)))
  (%br-mark tree))

(defun %br-tear-page-and-mark (tree)
  "Zero the second half of TREE's root page and leave it marked: a
page a kill caught part-way through its copy."
  (let* ((heap (graph-db::%bpt-heap tree))
         (root (graph-db::%bpt-root tree))
         (size (graph-db::%bpt-page-size tree)))
    (loop for offset from (+ root (floor size 2)) below (+ root size)
          do (graph-db::set-byte heap offset 0)))
  (%br-mark tree))

(defun %br-store (path tear)
  "A closed store at PATH: places a and b of kind x and c of kind y
committed, then a transaction that deletes a, moves b to kind y and
creates d of kind y, stopped after its writes reached the heap and
before any index, its log file left.  TEAR, when given, is then called
with the graph."
  (let ((g (%br-make path)))
    (unwind-protect
         (let ((*graph* g) a b)
           (def-view br-by-kind :lessp (br-place :br-graph)
             (:map (lambda (p) (yield (slot-value p 'kind) nil))))
           (with-transaction ()
             (setf a (id (make-br-place :code "a" :kind "x"
                                        :spot (make-point 1d0 1d0)))
                   b (id (make-br-place :code "b" :kind "x"
                                        :spot (make-point 2d0 2d0))))
             (make-br-place :code "c" :kind "y"
                            :spot (make-point 3d0 3d0)))
           (setf graph-db::*after-apply-tx-writes-hook*
                 (lambda () (error "stopped after the heap apply")))
           (handler-case
               (with-transaction ()
                 (mark-deleted (lookup-vertex a))
                 (let ((copy (copy (lookup-vertex b))))
                   (setf (slot-value copy 'kind) "y")
                   (save copy))
                 (make-br-place :code "d" :kind "y"
                                :spot (make-point 4d0 4d0)))
             (error () nil))
           (when tear
             (funcall tear g)))
      (setf graph-db::*after-apply-tx-writes-hook* nil)
      (close-graph g :snapshot-p nil))))

(defun %br-answers (g)
  "What each of G's five indexes on BR-PLACE answers."
  (let ((*graph* g))
    (flet ((codes (nodes)
             (sort (mapcar (lambda (n) (slot-value n 'code)) nodes)
                   #'string<)))
      (list :unique (loop for code in '("a" "b" "c" "d")
                          when (graph-db::unique-lookup g 'br-place 'code
                                                        code)
                            collect code)
            :ordered (list (codes (graph-db::index-lookup
                                   g 'br-place 'kind "x"))
                           (codes (graph-db::index-lookup
                                   g 'br-place 'kind "y")))
            :view (map-view (lambda (k id v) (declare (ignore id v)) k)
                            'br-place 'br-by-kind :graph g :collect-p t)
            :spatial (length
                      (remove-duplicates
                       (spatial-index-query-bbox
                        (first (all-spatial-indexes g))
                        0d0 0d0 10d0 10d0)
                       :test #'equalp))
            :count (list (multiple-value-list
                          (count-index-lookup g 'br-place 'kind "x"))
                         (multiple-value-list
                          (count-index-lookup g 'br-place 'kind "y")))))))

(defparameter +br-committed+
  '(:unique ("b" "c" "d")
    :ordered (() ("b" "c" "d"))
    :view ("y" "y" "y")
    :spatial 3
    :count ((0 nil) (3 nil)))
  "What the indexes answer once the stopped transaction is replayed.")

(defun %br-call-with-views-undeclared (thunk)
  "Run THUNK in an image that has no DEF-VIEW of :BR-GRAPH loaded: a
view is then known only from the store's views.dat."
  (let ((declared (gethash :br-graph graph-db::*schema-view-metadata*)))
    (unwind-protect
         (progn (remhash :br-graph graph-db::*schema-view-metadata*)
                (funcall thunk))
      (setf (gethash :br-graph graph-db::*schema-view-metadata*)
            declared))))

(defun %br-regenerations (thunk)
  "(values THUNK's value, how many times it regenerated a view)."
  (let ((orig (fdefinition 'graph-db::regenerate-view))
        (calls 0))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::regenerate-view)
                 (lambda (&rest args)
                   (incf calls)
                   (apply orig args)))
           (values (funcall thunk) calls))
      (setf (fdefinition 'graph-db::regenerate-view) orig))))

(defun %br-recovered-answers (tear &key undeclared-views)
  "Build the store, tear it with TEAR, open it, and answer.  With
UNDECLARED-VIEWS the open runs with no DEF-VIEW of the graph loaded.
=> the answers, and how many times the open regenerated a view."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (%br-store path tear)
      (flet ((answers ()
               (multiple-value-bind (g regenerations)
                   (%br-regenerations (lambda () (%br-open path)))
                 (unwind-protect (values (%br-answers g) regenerations)
                   (close-graph g :snapshot-p nil)
                   (collect-garbage)))))
        (if undeclared-views
            (%br-call-with-views-undeclared #'answers)
            (answers))))))

(test the-fixture-recovers-with-nothing-torn
  "Sanity for the tests below: the stopped transaction is replayed and
all five indexes answer what it committed."
  (is (equal +br-committed+ (%br-recovered-answers nil))))

(test an-interrupted-b-plus-tree-is-rebuilt-from-the-nodes
  "GH #528: each kind of index, its tree emptied and left marked as a
killed writer leaves it.  Read as it stands the tree answers nothing;
the open refuses it, rebuilds the index from the nodes, replays the
log, and every index answers what the transaction committed."
  (dolist (kind '(:unique :ordered :view :spatial :count))
    (is (equal +br-committed+
               (%br-recovered-answers
                (lambda (g) (%br-empty-and-mark (%br-tree g kind)))))
        "the ~S index" kind)))

(test a-torn-b-plus-page-is-rebuilt-from-the-nodes
  "GH #528: half of each index's root page zeroed, the mark left set."
  (dolist (kind '(:unique :ordered :view :spatial :count))
    (is (equal +br-committed+
               (%br-recovered-answers
                (lambda (g) (%br-tear-page-and-mark (%br-tree g kind)))))
        "the ~S index" kind)))


(test an-interrupted-view-is-regenerated-once
  "GH #528: a view whose tree was interrupted is regenerated by the
open's reconcile step when its DEF-VIEW is loaded, and by the open
itself when only the store knows it.  Once either way."
  (flet ((tear (g) (%br-empty-and-mark (%br-tree g :view))))
    (dolist (undeclared '(nil t))
      (multiple-value-bind (answers regenerations)
          (%br-recovered-answers #'tear :undeclared-views undeclared)
        (is (equal +br-committed+ answers)
            "views undeclared: ~S" undeclared)
        (is (= 1 regenerations)
            "views undeclared: ~S; regenerated ~D times" undeclared
            regenerations)))))
