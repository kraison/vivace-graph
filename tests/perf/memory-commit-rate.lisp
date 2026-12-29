;;;; A memory graph's commits and opens, before and after its journal
;;;; is the commit log (GH #10079; the plan's task 1).

(in-package #:graph-db/perf-test)

(defun %mc-device-args ()
  (list :peer-role :device
        :origin-id (make-array 16 :element-type '(unsigned-byte 8)
                                  :initial-element 3)
        :peer-host "localhost" :replication-port 0))

(defun %mc-open (opener loc device-p)
  "A memory graph at LOC by OPENER, at *PERF-DURABILITY* when that is
set: an engine before GH #10079 takes no level."
  (apply opener *perf-graph-name* loc
         (append (and device-p (%mc-device-args))
                 (and *perf-durability*
                      (list :durability *perf-durability*)))))

(defmacro with-memory-perf-graph ((g loc &key device-p) &body body)
  "BODY with G and *GRAPH* a new memory graph at LOC, a directory's
name.  Closed without a checkpoint at the end, if BODY left it open."
  `(let ((,g (%mc-open #'graph-db::make-memory-graph ,loc ,device-p)))
     (unwind-protect (let ((*graph* ,g)) ,@body)
       (when (graph-db::graph-open-p ,g)
         (ignore-errors (close-graph ,g :snapshot-p nil)))
       (collect-garbage))))

(defun %mc-edit (id k)
  (with-transaction ()
    (let ((node (copy (lookup-vertex id))))
      (setf (slot-value node 'val) k)
      (save node))))

(defun bench-memory-commit-writers ()
  "1, 4 and 16 writers on a memory graph, each editing a node of its
own in transactions of one edit: BENCH-COMMIT-WRITERS' twin."
  (dolist (threads '(1 4 16))
    (let ((each (ceiling (scale 8000) threads)))
      (with-temp-directory (dir)
        (with-memory-perf-graph (g (namestring dir))
          (let ((ids (insert-p-nodes threads)))
            (timed-ops ((format nil "memory-commit-writers-~D" threads)
                        (* threads each))
              (mapc #'bordeaux-threads:join-thread
                    (loop for id across ids
                          collect
                          (let ((id id))
                            (bordeaux-threads:make-thread
                             (lambda ()
                               (let ((*graph* g))
                                 (dotimes (k each) (%mc-edit id k))))
                             :name "perf-writer")))))))))))

(defun %mc-journal-open (device-p)
  "The open of a memory graph whose image holds (SCALE 20000) nodes and
whose journal (SCALE 8000) commits after it, then the open after a
checkpoint, for a plain graph or a device."
  (let ((n (scale 20000))
        (commits (scale 8000))
        (kind (if device-p "device" "plain")))
    (with-temp-directory (dir)
      (let ((loc (namestring dir)))
        (with-memory-perf-graph (g loc :device-p device-p)
          (let ((ids (insert-p-nodes n)))
            (graph-db::checkpoint-memory-graph g)
            (dotimes (k commits)
              (%mc-edit (aref ids (mod k n)) (- -1 k)))))
        (flet ((reopen (label)
                 (let (g)
                   (timed-seconds ((format nil "memory-open-~A-~A"
                                           label kind))
                     (setf g (%mc-open #'graph-db::open-memory-graph
                                       loc device-p)))
                   g)))
          (let ((g (reopen "journal")))
            (unwind-protect
                 (let ((*graph* g))
                   (assert (= n (count-vertices g)))
                   (graph-db::checkpoint-memory-graph g))
              (close-graph g :snapshot-p nil)))
          (collect-garbage)
          (let ((g (reopen "checkpointed")))
            (unwind-protect (assert (= n (count-vertices g)))
              (close-graph g :snapshot-p nil))))))))

(defun bench-memory-journal-open ()
  (%mc-journal-open nil)
  (%mc-journal-open t))
