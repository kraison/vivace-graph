;;;; Edge kind counting and walk endpoints (GH #553, design 5.2).

(in-package #:graph-db.gui)

(defun %edge-kind-counts (graph vertex)
  "Live edge counts of VERTEX in GRAPH as (DIRECTION TYPE-SYMBOL COUNT),
sorted by direction (:OUT first) then type name (design 5.2).
Soft-deleted edges stay in ve-index until compaction, so MAP-EDGES is
used to count live edges."
  (let ((edge-types (graph-db.query:schema-type-names graph :edge))
        (result '()))
    (dolist (dir '(:out :in))
      (let ((counts (make-hash-table :test 'eq)))
        (graph-db:map-edges
         (lambda (e)
           (incf (gethash (class-name (class-of e)) counts 0)))
         graph :vertex vertex :direction dir)
        (dolist (type-sym edge-types)
          (let ((n (gethash type-sym counts 0)))
            (when (plusp n)
              (push (list dir type-sym n) result))))
        (let ((extras '()))
          (maphash (lambda (sym n)
                     (unless (member sym edge-types :test #'eq)
                       (push (list dir sym n) extras)))
                   counts)
          (dolist (item (sort extras #'string<
                              :key (lambda (x) (%wire-symbol (second x)))))
            (push item result)))))
    (nreverse result)))
