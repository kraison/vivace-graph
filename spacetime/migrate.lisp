(in-package :graph-db.spacetime)

(defun moved-claim (graph old-id)
  "Return the link claim moved from deleted vertex OLD-ID in GRAPH, or
NIL when OLD-ID left no trace (GH #636, spec 9)."
  (let ((v (graph-db:lookup-vertex old-id :graph graph)))
    (when (and v (%claim-p v))
      (let ((key (claim-identity-key v)))
        (find-if (lambda (c)
                   (and (slot-exists-p c 'moved-from)
                        (equalp old-id (claim-moved-from c))))
                 (claims-by-identity-key graph key))))))

(defmethod graph-db:resolve-moved-node ((graph graph-db::graph) id)
  (moved-claim graph id))
