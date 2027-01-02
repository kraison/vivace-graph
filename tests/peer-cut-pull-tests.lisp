;;;; A device stopped part way through a pull (GH #573).
;;;;
;;;; A device applies what it pulls in steps, with no journal: the node to the
;;;; heap, then its views and indexes, then the cursor and the op's id.  Cut
;;;; between the first two, and the hub's sending the op again left the views
;;;; with the old value too.  In memory, what was pulled since the last
;;;; checkpoint was lost for good, the cursor being past it.  The cuts here are
;;;; errors thrown at those points, and the ops are applied as the device's
;;;; writer does; the device helpers are peer-vector-tests.lisp's.

(in-package #:graph-db/test)

(def-suite peer-cut-pull-suite
  :description "A device whose pull was cut short."
  :in graph-db-suite)

(in-suite peer-cut-pull-suite)

(defvar *ppk-cut* nil
  "When true, the counting view's map function signals: a pull cut after
the heap write and before the views.")

(defun ppk-view ()
  (def-view ppk-by-title :lessp (pv-doc :graph-db-peer-vector-test)
    (:map (lambda (doc)
            (when *ppk-cut*
              (error "A pull cut before the views."))
            (let ((title (slot-value doc 'title)))
              (when title
                (yield title 1)))))
    (:reduce (lambda (keys values)
               (declare (ignore keys))
               (reduce #'+ values)))))

(defmacro with-ppk-device ((g dir) &body body)
  "WITH-PV-DEVICE with the counting view.  Its definition goes with the
device: the registry is the image's."
  (let ((specs (gensym "SPECS")))
    `(let ((,specs (gethash *pv-graph-name*
                            graph-db::*schema-view-metadata*)))
       (unwind-protect
            (with-pv-device (,g ,dir)
              (ppk-view)
              ,@body)
         (setf (gethash *pv-graph-name* graph-db::*schema-view-metadata*)
               ,specs)))))

(defun ppk-counts (graph)
  (sort (map-reduced-view (lambda (key id value)
                            (declare (ignore id))
                            (cons key value))
                          'pv-doc 'ppk-by-title :graph graph :collect-p t)
        #'string< :key #'car))

(defun ppk-pending-p (dir)
  (probe-file (merge-pathnames "pull-pending.dat" dir)))

(defun ppk-resync-needed-p (dir)
  (probe-file (merge-pathnames "resync-needed.dat" dir)))

(test a-pull-cut-before-the-views-is-put-right-at-open
  "The heap had the new name and the views the old.  The views are built
again at open, and the op sent again finds them right."
  (with-ppk-device (g dir)
    (let* ((old (pv-data "old" 0.5 0.5))
           (new (pv-data "new" 0.5 0.5))
           (a (pv-ship g (gen-id) old)))
      (signals error
        (let ((*ppk-cut* t))
          (pv-edit g a old new)))
      (close-graph g :snapshot-p nil)
      (setf g (pv-open #'open-graph dir))
      (is-true (ppk-pending-p dir) "the repair leaves it to a clean close")
      (let ((*graph* g))
        (pv-edit g a old new)
        (is (equal '(("new" . 1)) (ppk-counts g))))
      (close-graph g :snapshot-p nil)
      (is-false (ppk-pending-p dir) "the clean close takes it up")
      (setf g (pv-open #'open-graph dir)))))

(test a-pull-cut-before-the-op-is-noted-is-right
  "The heap and the views had the new name, and the cursor and the op's id
did not.  The op sent again changes nothing."
  (with-ppk-device (g dir)
    (let* ((old (pv-data "old" 0.5 0.5))
           (new (pv-data "new" 0.5 0.5))
           (a (pv-ship g (gen-id) old))
           (persist (fdefinition 'graph-db::persist-peer-pull-cursor)))
      (unwind-protect
           (progn
             (setf (fdefinition 'graph-db::persist-peer-pull-cursor)
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     (error "A pull cut before the op is noted.")))
             (signals error (pv-edit g a old new)))
        (setf (fdefinition 'graph-db::persist-peer-pull-cursor) persist))
      (close-graph g :snapshot-p nil)
      (setf g (pv-open #'open-graph dir))
      (let ((*graph* g))
        (pv-edit g a old new)
        (is (equal '(("new" . 1)) (ppk-counts g)))))))

(test a-clean-close-takes-the-pull-marker-up
  "A disk device's pull is safe once a clean close has written its
sidecars, and the open after it repairs nothing."
  (with-ppk-device (g dir)
    (is-false (ppk-pending-p dir))
    (pv-ship g (gen-id) (pv-data "a" 0.5 0.5))
    (is-true (ppk-pending-p dir))
    (close-graph g :snapshot-p nil)
    (is-false (ppk-pending-p dir))
    (setf g (pv-open #'open-graph dir))
    (is (equal '(("a" . 1)) (ppk-counts g)))))

(test a-device-close-that-lost-writes-keeps-its-pull-pending
  "GH #10021: what was pulled is not safe, whichever file was lost, and
closing the device again does not make it so."
  (dolist (name '("heap.dat" "applied-ops"))
    (with-ppk-device (g dir)
      (pv-ship g (gen-id) (pv-data "a" 0.5 0.5))
      (signals close-lost-writes-error
        (with-lost-flushes (path (search name path))
          (close-graph g :snapshot-p nil)))
      (is-true (ppk-pending-p dir) "~A" name)
      (close-graph g :snapshot-p nil)
      (is-true (ppk-pending-p dir) "~A, closed again" name))))

(defun ppk-memory-device (opener dir)
  (funcall opener *pv-graph-name* dir
           :peer-role :device :origin-id (id16 3)
           :peer-host "localhost" :replication-port 0))

(defmacro with-ppk-memory-device ((g dir) &body body)
  "A memory device with the counting view in a new directory.  BODY may
close it and set G to another."
  (let ((temp (gensym "TEMP")) (specs (gensym "SPECS")))
    `(let ((,specs (gethash *pv-graph-name*
                            graph-db::*schema-view-metadata*)))
       (unwind-protect
            (with-temp-directory (,temp)
              (let* ((,dir (namestring ,temp))
                     (,g (ppk-memory-device #'graph-db::make-memory-graph
                                            ,dir)))
                (unwind-protect
                     (let ((*graph* ,g))
                       (ppk-view)
                       ,@body)
                  (ignore-errors (close-graph ,g :snapshot-p nil)))))
         (setf (gethash *pv-graph-name* graph-db::*schema-view-metadata*)
               ,specs)))))

(defun ppk-title (graph id)
  (let ((node (lookup-vertex id :graph graph)))
    (and node (slot-value node 'title))))

(test a-memory-device-that-lost-its-pull-resyncs-in-full
  "Closed without a checkpoint after a pull, it opens with what its last
checkpoint had, while its cursor is past the pull: its next sync asks
for everything."
  (with-temp-directory (temp)
    (let* ((dir (namestring temp))
           (g (ppk-memory-device #'graph-db::make-memory-graph dir)))
      (unwind-protect
           (let* ((*graph* g)
                  (old (pv-data "old" 0.5 0.5))
                  (a (pv-ship g (gen-id) old)))
             (graph-db::checkpoint-memory-graph g)
             (is-false (ppk-pending-p dir) "a checkpoint takes it up")
             (pv-edit g a old (pv-data "new" 0.5 0.5))
             (is-true (ppk-pending-p dir))
             (close-graph g :snapshot-p nil)
             (setf g (ppk-memory-device #'graph-db::open-memory-graph dir))
             (is (equal "old" (ppk-title g a)) "the pull is lost")
             (is-true (ppk-resync-needed-p dir))
             (is-true (ppk-pending-p dir) "it waits for a checkpoint"))
        (ignore-errors (close-graph g :snapshot-p nil))))))

(test a-memory-device-checkpointed-after-its-pull-keeps-it
  (with-temp-directory (temp)
    (let* ((dir (namestring temp))
           (g (ppk-memory-device #'graph-db::make-memory-graph dir)))
      (unwind-protect
           (let* ((*graph* g)
                  (old (pv-data "old" 0.5 0.5))
                  (a (pv-ship g (gen-id) old)))
             (pv-edit g a old (pv-data "new" 0.5 0.5))
             (graph-db::checkpoint-memory-graph g)
             (close-graph g :snapshot-p nil)
             (setf g (ppk-memory-device #'graph-db::open-memory-graph dir))
             (is (equal "new" (ppk-title g a)))
             (is-false (ppk-resync-needed-p dir)))
        (ignore-errors (close-graph g :snapshot-p nil))))))

(test a-memory-device-checkpointed-after-a-failed-pull-is-put-right
  "The checkpoint wrote the new name with the view's old one.  The marker
stayed down, so the open builds the views again from the nodes."
  (with-ppk-memory-device (g dir)
    (let* ((old (pv-data "old" 0.5 0.5))
           (a (pv-ship g (gen-id) old)))
      (graph-db::checkpoint-memory-graph g)
      (signals error
        (let ((*ppk-cut* t))
          (pv-edit g a old (pv-data "new" 0.5 0.5))))
      (graph-db::checkpoint-memory-graph g)
      (is-true (ppk-pending-p dir) "a checkpoint keeps it after a failure")
      (close-graph g :snapshot-p nil)
      (setf g (ppk-memory-device #'graph-db::open-memory-graph dir))
      (is (equal '(("new" . 1)) (ppk-counts g)))
      (is-true (ppk-resync-needed-p dir))
      ;; The repair is in RAM only: the marker stays for the checkpoint.
      (is-true (ppk-pending-p dir) "the repair leaves the marker down")
      (close-graph g :snapshot-p nil)
      (setf g (ppk-memory-device #'graph-db::open-memory-graph dir))
      (is (equal '(("new" . 1)) (ppk-counts g)) "repaired again")
      (graph-db::checkpoint-memory-graph g)
      (is-false (ppk-pending-p dir) "a checkpoint takes it up"))))

(test a-purge-cut-part-way-is-finished-at-open
  "Stopped after the type index and before the table, the node was still
there to look up and gone from every walk of its type."
  (with-ppk-device (g dir)
    (let ((a (pv-ship g (gen-id) (pv-data "gone" 0.5 0.5))))
      (signals error
        (let ((*ppk-cut* t))
          (graph-db::apply-peer-purge g (list a))))
      (close-graph g :snapshot-p nil)
      (setf g (pv-open #'open-graph dir))
      (let ((*graph* g))
        (is (null (lookup-vertex a)) "the purge is finished")
        (is (null (ppk-counts g)))
        (is-false (probe-file (merge-pathnames "purge-pending.dat" dir)))))))

(test a-deferred-recovery-sync-keeps-asking-for-a-full-one
  "A deferred node holds back the purge of a full resync, so the device
asks again until one is not."
  (with-ppk-device (g dir)
    (let ((session (fdefinition 'graph-db::peer-sync-session))
          (finish (fdefinition 'graph-db::finish-lost-pull-resync))
          (calls '())
          (finished 0)
          (deferred (list (gen-id))))
      (graph-db::%touch-file (merge-pathnames "resync-needed.dat" dir))
      (unwind-protect
           (progn
             (setf (fdefinition 'graph-db::peer-sync-session)
                   (lambda (graph &rest options)
                     (declare (ignore graph))
                     (push (getf options :purge-unshipped) calls)
                     (list :deferred deferred))
                   ;; The sync's end builds the views again (GH #10121).
                   (fdefinition 'graph-db::finish-lost-pull-resync)
                   (lambda (graph)
                     (incf finished)
                     (funcall finish graph)))
             (graph-db::peer-sync g)
             (is-true (and calls (every #'identity calls))
                      "every session purges what is not shipped")
             (is-true (ppk-resync-needed-p dir) "kept while deferred")
             (is (= 0 finished) "and nothing is built again")
             (setf deferred nil)
             (graph-db::peer-sync g)
             (is-false (ppk-resync-needed-p dir) "gone once none is")
             (is (= 1 finished) "by the sync's end")
             ;; No mark, no end to make.
             (graph-db::peer-sync g)
             (is (= 1 finished)))
        (setf (fdefinition 'graph-db::peer-sync-session) session
              (fdefinition 'graph-db::finish-lost-pull-resync)
              finish)))))
