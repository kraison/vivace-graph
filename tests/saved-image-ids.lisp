;;;; Run by tests/saved-image-ids.sh (GH #10028): what each start of a
;;;; saved image does to one store.

(in-package :graph-db)

(def-vertex si-item () ((n :type string)) :si-graph)
(def-edge si-link () () :si-graph)

(defun si-dir (name)
  (concatenate 'string (uiop:getenv "SI_ROOT") name "/"))

(defun si-store (start)
  "The store of the first start, or of a later one."
  (let ((*system-directory* (si-dir "sys")))
    (ensure-directories-exist *system-directory*)
    (if (= start 1)
        (make-graph :si-graph (si-dir "store") :buffer-pool-size 100)
        (open-graph :si-graph (si-dir "store") :buffer-pool-size 100))))

(defun si-count (table)
  (let ((n 0))
    (map-lhash (lambda (pair) (declare (ignore pair)) (incf n)) table)
    n))

(defun si-start (start)
  "Commit two vertices and an edge, and print what the store holds and
an id from each of the other generators."
  (let* ((g (si-store start))
         (*graph* g))
    (with-transaction ()
      (let ((a (make-si-item :n (format nil "~D a" start)))
            (b (make-si-item :n (format nil "~D b" start))))
        (make-si-link :from a :to b)))
    (format t "~&START ~D vertices ~D edges ~D~%" start
            (si-count (vertex-table g)) (si-count (edge-table g)))
    (format t "~&ID tagged ~A~%ID op ~A~%ID plain ~A~%ID vertex ~A~%"
            (string-id (gen-v8-uuid 1)) (string-id (gen-op-id))
            (string-id (gen-id)) (string-id (gen-vertex-id)))
    (close-graph g :snapshot-p nil)
    (finish-output)))
