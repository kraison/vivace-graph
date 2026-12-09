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

(defun %resolve-edge-type (graph name)
  "Resolve wire edge type NAME in GRAPH without interning."
  (find name (graph-db.query:schema-type-names graph :edge)
        :key #'symbol-name :test #'string-equal))

(defun %parse-direction (raw)
  "Parse direction parameter RAW into :OUT or :IN, or NIL."
  (cond
    ((string-equal raw "out") :out)
    ((string-equal raw "in") :in)
    (t nil)))

(defun %split-comma-ids (raw)
  "Split comma-separated string RAW into a list of substrings."
  (loop for start = 0 then (1+ pos)
        for pos = (position #\, raw :start start)
        collect (subseq raw start pos)
        while pos))

(defun %walk-neighbors-page (graph center dir edge-type limit place)
  "Walk adjacency lists for CENTER, DIR, EDGE-TYPE from PLACE.
Returns (VALUES EDGES NODES NEXT-PLACE)."
  (let* ((type-ids (sort (copy-list
                          (graph-db::resolve-node-type-ids
                           edge-type :edge :graph graph))
                         #'<))
         (start-tid (when place (first place)))
         (start-id (when place (second place)))
         (start-pos (if place (third place) 0))
         (started (null place))
         (read-count 0)
         (edges '())
         (nodes '())
         (seen-nodes (make-hash-table :test 'equal))
         (last-tid nil)
         (last-id nil)
         (last-pos 0)
         (next-place nil))
    (block walk
      (dolist (tid type-ids)
        (when (or started (= tid start-tid))
          (let* ((key (graph-db::make-ve-key :id (graph-db::id center)
                                            :type-id tid))
                 (il (ecase dir
                       (:out (graph-db::lookup-ve-out-index-list key graph))
                       (:in (graph-db::lookup-ve-in-index-list key graph))))
                 (skip (if (and (not started) (= tid start-tid) il)
                           (%cursor-skip-count il start-id start-pos)
                           0))
                 (pos 0))
            (setf started t)
            (when il
              (graph-db::map-index-list
               (lambda (eid)
                 (incf pos)
                 (when (> pos skip)
                   (when (or (>= (length edges) limit)
                             (>= read-count *read-step*))
                     (setf next-place (list last-tid last-id last-pos))
                     (return-from walk))
                   (setf last-tid tid
                         last-id eid
                         last-pos pos)
                   (incf read-count)
                   (let ((e (graph-db:lookup-edge eid :graph graph)))
                     (when (and e
                                (graph-db::active-edge-p
                                 e :graph graph
                                 :known-live (list (graph-db::id center))))
                       (let* ((far-id (if (eq dir :out)
                                          (graph-db::to e)
                                          (graph-db::from e)))
                              (far (graph-db:lookup-vertex
                                    far-id :graph graph)))
                         (when (typep far 'graph-db::vertex)
                           (push e edges)
                           (let ((sid (graph-db:string-id far)))
                             (unless (gethash sid seen-nodes)
                               (setf (gethash sid seen-nodes) t)
                               (push far nodes)))))))))
               il))))))
    (values (nreverse edges) (nreverse nodes) next-place)))

(def-gui-handler api-graph-neighbors (params)
  "GET /api/graphs/:name/neighbors/:id (design 5.3, GH #553)."
  (with-gui-graph (graph params)
    (let* ((id (%parse-node-id (param params :id)))
           (type-raw (param params "type"))
           (dir-raw (param params "direction"))
           (limit (min (%parse-limit params 20) 100))
           (after-raw (param params "after")))
      (cond
        ((null id)
         (gui-error 400 "malformed-id"
                    (format nil "Malformed node id ~A" (param params :id))))
        ((or (null type-raw) (string= type-raw ""))
         (gui-error 400 "missing-type" "Missing edge type parameter"))
        ((null (%parse-direction dir-raw))
         (gui-error 400 "bad-direction"
                    (format nil "Bad direction ~A" dir-raw)))
        (t
         (let ((edge-type (%resolve-edge-type graph type-raw))
               (dir (%parse-direction dir-raw)))
           (if (null edge-type)
               (gui-error 404 "unknown-type"
                          (format nil "Unknown edge type ~A" type-raw))
               (let* ((search (list :neighbors
                                    (param params :id)
                                    (%wire-symbol edge-type)
                                    (string-downcase dir-raw)))
                      (place (when (and after-raw (not (string= after-raw "")))
                               (handler-case
                                   (%validate-walk-place
                                    (%decode-place search after-raw))
                                 (malformed-after-error ()
                                   (return-from api-graph-neighbors
                                     (gui-error 400 "malformed-after"
                                                "Malformed after cursor")))))))
                 (graph-db:with-read-snapshot (graph)
                   (let ((center (graph-db:lookup-vertex id :graph graph)))
                     (if (not (typep center 'graph-db::vertex))
                         (gui-error 404 "unknown-node"
                                    (format nil "Unknown node ~A"
                                            (param params :id)))
                         (let ((chosen (%request-names params graph)))
                           (multiple-value-bind (edges nodes next-place)
                               (%walk-neighbors-page
                                graph center dir edge-type limit place)
                             (%json-response
                              (list
                               (cons :nodes
                                     (%arr
                                      (mapcar
                                       (lambda (v)
                                         (%obj (%vertex-brief
                                                v :chosen chosen :more t)))
                                       nodes)))
                               (cons :edges
                                     (%arr
                                      (mapcar
                                       (lambda (e)
                                         (%obj
                                          (list
                                           (cons :id (graph-db:string-id e))
                                           (cons :type
                                                 (%wire-symbol
                                                  (class-name (class-of e))))
                                           (cons :from
                                                 (graph-db:string-id
                                                  (graph-db::from e)))
                                           (cons :to
                                                 (graph-db:string-id
                                                  (graph-db::to e))))))
                                       edges)))
                               (cons :next
                                     (when next-place
                                       (%encode-place
                                        search next-place))))))))))))))))))

(def-gui-handler api-graph-briefs (params)
  "GET /api/graphs/:name/briefs (design 5.7, GH #553)."
  (with-gui-graph (graph params)
    (let ((ids-raw (param params "ids")))
      (when (or (null ids-raw) (string= ids-raw ""))
        (return-from api-graph-briefs
          (gui-error 400 "missing-ids" "Missing ids parameter")))
      (let ((raw-list (%split-comma-ids ids-raw)))
        (when (> (length raw-list) 100)
          (return-from api-graph-briefs
            (gui-error 400 "too-many-ids" "Too many ids (max 100)")))
        (let ((parsed-ids
                (mapcar (lambda (s)
                          (or (%parse-node-id s)
                              (return-from api-graph-briefs
                                (gui-error 400 "malformed-id"
                                           (format nil "Malformed id ~A"
                                                   s)))))
                        raw-list))
              (chosen (%request-names params graph)))
          (graph-db:with-read-snapshot (graph)
            (let ((briefs
                    (loop for pid in parsed-ids
                          for v = (graph-db:lookup-vertex pid :graph graph)
                          when (and (typep v 'graph-db::vertex)
                                    (not (graph-db::deleted-p v)))
                            collect (%obj (%vertex-brief
                                           v :chosen chosen)))))
              (%json-response
               (list (cons :nodes (%arr briefs)))))))))))
