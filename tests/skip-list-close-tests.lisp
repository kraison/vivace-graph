;;;; A graph's close frees what each on-disk skip list's removals
;;;; deferred (GH #637).  One class carries every kind of index, on the
;;;; skip-list backend, as tests/bplus-recovery-tests.lisp does on the
;;;; B+ tree.

(in-package #:graph-db/test)

(def-suite skip-list-close-suite
  :description "A close frees the nodes a skip list's removals deferred."
  :in graph-db-suite)

(in-suite skip-list-close-suite)

(def-vertex sc-place ()
  ((code :type string :unique t)
   (kind :type string :index t)
   (spot :type geometry :index t))
  :sc-graph)

(def-count-index sc-place (kind) :sc-graph :name sc-kind-count)

(defparameter *sc-kinds* '(:unique :ordered :view :spatial :count))

(defun %sc-list (g kind)
  "The skip list behind G's index of KIND on SC-PLACE."
  (flet ((the-one (table accessor)
           (let ((found '()))
             (maphash (lambda (k index)
                        (when (eq (car k) 'sc-place)
                          (push (funcall accessor index) found)))
                      table)
             (assert (= 1 (length found)))
             (first found))))
    (let ((sl (ecase kind
                (:unique (the-one (graph-db::unique-indexes g)
                                  #'graph-db::unique-index-skip-list))
                (:ordered (the-one (graph-db::secondary-indexes g)
                                   #'graph-db::slot-index-skip-list))
                (:view (graph-db::view-skip-list
                        (graph-db::lookup-view g 'sc-place 'sc-by-kind)))
                (:spatial (the-one (graph-db::spatial-indexes g)
                                   #'graph-db::spatial-index-skip-list))
                (:count (graph-db::count-index-skip-list
                         (graph-db::%require-count-index g 'sc-place
                                                         'kind))))))
      (assert (typep sl 'graph-db::skip-list) ()
              "the ~S index is not on a skip list" kind)
      sl)))

(defun %sc-contents (g)
  "Each index's entries, by kind."
  (mapcar (lambda (kind) (cons kind (skip-list-to-list (%sc-list g kind))))
          *sc-kinds*))

(defun %sc-free (location addresses)
  "How many of the blocks at ADDRESSES the heap file at LOCATION holds
free."
  (let ((m (graph-db::open-memory location)))
    (unwind-protect
         (count-if (lambda (addr)
                     (graph-db::allocation-free-p
                      m (- addr graph-db::+allocation-header-size+)))
                   addresses)
      (graph-db::close-memory m))))

(test a-close-frees-what-each-index-deferred
  "Two of three places deleted: each index unlinked their entries and
deferred the blocks.  After the close every one is free, the reopened
indexes read as before, and an add that may reuse the blocks and its
delete leave them so."
  (with-temp-directory (dir)
    (let ((path (namestring dir)) deferred location before)
      (let ((g (make-graph :sc-graph path :buffer-pool-size 1000)))
        (unwind-protect
             (let ((*graph* g) a c)
               (def-view sc-by-kind :lessp (sc-place :sc-graph)
                 (:map (lambda (p) (yield (slot-value p 'kind) nil))))
               (with-transaction ()
                 (setf a (id (make-sc-place :code "a" :kind "x"
                                            :spot (make-point 1d0 1d0))))
                 (make-sc-place :code "b" :kind "x"
                                :spot (make-point 2d0 2d0))
                 (setf c (id (make-sc-place :code "c" :kind "y"
                                            :spot (make-point 3d0 3d0)))))
               (with-transaction ()
                 (mark-deleted (lookup-vertex a))
                 (mark-deleted (lookup-vertex c)))
               (setf deferred
                     (mapcar (lambda (kind)
                               (cons kind (copy-list
                                           (graph-db::%sl-deferred-frees
                                            (%sc-list g kind)))))
                             *sc-kinds*)
                     location (graph-db::memory-location (graph-db::indexes g))
                     before (%sc-contents g))
               (dolist (entry deferred)
                 (is (plusp (length (cdr entry)))
                     "precondition: the ~S index deferred nothing"
                     (car entry))
                 (is (eq (graph-db::indexes g)
                         (graph-db::%sl-heap (%sc-list g (car entry))))
                     "precondition: the ~S index is not in indexes.dat"
                     (car entry))))
          (close-graph g :snapshot-p nil)))
      (dolist (entry deferred)
        (is (= (length (cdr entry)) (%sc-free location (cdr entry)))
            "the ~S index's blocks are not all free" (car entry)))
      (let ((g (open-graph :sc-graph path :buffer-pool-size 1000)))
        (unwind-protect
             (let ((*graph* g))
               (is (equalp before (%sc-contents g)))
               (let ((d (with-transaction ()
                          (id (make-sc-place :code "d" :kind "z"
                                             :spot (make-point 4d0 4d0))))))
                 (with-transaction () (mark-deleted (lookup-vertex d))))
               (is (equalp before (%sc-contents g))))
          (close-graph g :snapshot-p nil))))))

(test a-close-whose-index-cannot-free-still-closes
  "A failure to free warns, and the close goes on: the blocks are
unreachable either way, as with the retired count maps' free."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (g (make-graph :sc-graph path :buffer-pool-size 1000))
           (warnings '()))
      (unwind-protect
           (call-with-swapped
            'graph-db::close-skip-list
            (lambda (orig sl)
              (declare (ignore orig sl))
              (error "refused"))
            (lambda ()
              (handler-bind ((warning
                               (lambda (w)
                                 (push (princ-to-string w) warnings)
                                 (muffle-warning w))))
                (close-graph g :snapshot-p nil))))
        (ignore-errors (close-graph g :snapshot-p nil)))
      (is-false (graph-db::graph-open-p g))
      (is-false (probe-file (format nil "~A/.dirty" path)))
      (is (some (lambda (w) (search "could not free" w)) warnings)
          "no warning named the failure: ~S" warnings))))
