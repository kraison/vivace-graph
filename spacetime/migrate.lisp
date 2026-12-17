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

(defvar *migration-excluded-families* nil
  "List of claim family parent class names skipped by link-claims migration
(GH #636).")

(define-condition migration-unresolved-ends (error)
  ((ends :initarg :ends :reader migration-unresolved-ends-ends))
  (:report (lambda (c s)
             (format s "Migration refused: ~D unresolved link end(s)."
                     (length (migration-unresolved-ends-ends c))))))

(define-condition migration-refused-on-peer-store (error)
  ((steps :initarg :steps :reader migration-refused-on-peer-store-steps))
  (:report (lambda (c s)
             (format s "Migration refused on peer store for step(s): ~
                        ~{~A~^, ~}."
                     (migration-refused-on-peer-store-steps c)))))

(defun %migratable-link-families (graph)
  (let ((out nil))
    (maphash (lambda (name fam)
               (declare (ignore name))
               (when (and (claim-family-link fam)
                          (claim-family-in-store-p (claim-family-parent fam)
                                                   graph)
                          (not (member (claim-family-parent fam)
                                       *migration-excluded-families*)))
                 (push fam out)))
             *claim-families*)
    out))

(defun %link-thing-namespace-p (namespace)
  (or (eq namespace :claim)
      (not (null (ignore-errors (namespace-sources namespace))))))

(defun %link-claims-fingerprint ()
  (let ((pairs nil))
    (maphash (lambda (name fam)
               (declare (ignore name))
               (when (and (claim-family-link fam)
                          (not (member (claim-family-parent fam)
                                       *migration-excluded-families*)))
                 (let ((fname (symbol-name (claim-family-parent fam))))
                   (dolist (lc (claim-link-classes (claim-family-parent fam)))
                     (push (cons fname (claim-link-relation lc)) pairs)))))
             *claim-families*)
    (sort pairs (lambda (a b)
                  (or (string< (car a) (car b))
                      (and (string= (car a) (car b))
                           (string< (cdr a) (cdr b))))))))

(defun %vertex-claims-to-move (graph)
  (let ((out nil))
    (dolist (fam (%migratable-link-families graph) (nreverse out))
      (let ((parent (claim-family-parent fam))
            (binary (claim-family-binary fam)))
        (dolist (lc (claim-link-classes parent))
          (let ((rel (claim-link-relation lc)))
            (when (plusp (graph-db:count-index-lookup
                          graph parent '(relation) rel))
              (dolist (c (claims-by-relation graph parent rel))
                (when (and (typep c 'graph-db:vertex)
                           (typep c binary)
                           (not (graph-db:deleted-p c))
                           (%link-thing-namespace-p
                            (claim-object-namespace c)))
                  (push (list c fam lc) out))))))))))

(defun %end-resolution-status (graph ns key)
  (if (eq ns :claim)
      (let ((cands (claims-by-identity-key graph key)))
        (cond ((null cands) (values nil :none))
              ((cdr cands) (values nil :ambiguous))
              (t (values (first cands) nil))))
      (let ((cands (%same-store-candidates graph ns key nil)))
        (cond ((and cands (null (cdr cands)))
               (values (first cands) nil))
              ((cdr cands)
               (values nil :ambiguous))
              (t
               (let ((other (ignore-errors (resolve-endpoint ns key))))
                 (values nil (if other :another-store :none))))))))

(defun unresolved-link-ends (graph)
  "Return a list of plists describing every unresolved end of claims that
MOVE-LINK-CLAIMS would move in GRAPH, excluding gone ends (GH #636)."
  (let ((counts (make-hash-table :test 'equal))
        (entries nil))
    (dolist (item (%vertex-claims-to-move graph))
      (destructuring-bind (claim fam lc) item
        (let ((fname (claim-family-parent fam))
              (rel (claim-link-relation lc)))
          (dolist (role '(:subject :object))
            (unless (%gone-end-p graph claim role)
              (let ((ns (if (eq role :subject)
                            (claim-subject-namespace claim)
                            (claim-object-namespace claim)))
                    (key (if (eq role :subject)
                             (claim-subject-key claim)
                             (claim-object-key claim))))
                (multiple-value-bind (node reason)
                    (%end-resolution-status graph ns key)
                  (declare (ignore node))
                  (when reason
                    (let ((k (list fname rel role ns key reason)))
                      (unless (gethash k counts)
                        (push k entries))
                      (incf (gethash k counts 0)))))))))))
    (mapcar (lambda (k)
              (destructuring-bind (f r role ns key reason) k
                (list :family f :relation r :role role
                      :namespace ns :key key :reason reason
                      :count (gethash k counts))))
            (nreverse entries))))

(defun %claim-copy-slots (from-claim to-claim)
  (dolist (slot '(standing confidence extent-sexp geometry
                  precision-m fraction producer rule-version method
                  recorded-at touched-at))
    (when (and (slot-exists-p from-claim slot)
               (slot-exists-p to-claim slot)
               (slot-boundp from-claim slot)
               (or (not (slot-boundp to-claim slot))
                   (not (equal (slot-value from-claim slot)
                               (slot-value to-claim slot)))))
      (setf (slot-value to-claim slot) (slot-value from-claim slot)))))

(defun %claim-to-link-args (graph claim from-node to-node moved-from)
  (let ((args (list :graph graph
                    :subject-namespace (claim-subject-namespace claim)
                    :subject-key (claim-subject-key claim)
                    :relation (claim-relation claim)
                    :object-namespace (claim-object-namespace claim)
                    :object-key (claim-object-key claim)
                    :producer (claim-producer claim)
                    :standing (claim-standing claim)
                    :subject-node from-node
                    :object-node to-node
                    :moved-from moved-from
                    :carried-epoch (claim-commit-epoch claim)
                    :revision (graph-db::revision claim))))
    (when (and (slot-exists-p claim 'confidence)
               (slot-boundp claim 'confidence))
      (setf args (append args (list :confidence (claim-confidence claim)))))
    (when (and (slot-exists-p claim 'extent-sexp)
               (slot-boundp claim 'extent-sexp))
      (setf args (append args (list :extent-sexp (claim-extent-sexp claim)))))
    (when (and (slot-exists-p claim 'rule-version)
               (slot-boundp claim 'rule-version))
      (setf args (append args
                         (list :rule-version (claim-rule-version claim)))))
    (when (and (slot-exists-p claim 'method)
               (slot-boundp claim 'method))
      (setf args (append args (list :method (claim-method claim)))))
    args))

(defun %delete-claim-own-edges (graph claim)
  (dolist (e (append (graph-db:outgoing-edges claim :graph graph)
                     (graph-db:incoming-edges claim :graph graph)))
    (when (typep e '(or subject-of object-of producer-of))
      (graph-db:delete-node e graph))))

(defun %citing-link-claims (graph claim)
  (let ((out nil)
        (key (claim-identity-key claim))
        (cid (graph-db:id claim)))
    (maphash (lambda (name fam)
               (declare (ignore name))
               (when (and (claim-family-link fam)
                          (claim-family-in-store-p (claim-family-parent fam)
                                                   graph))
                 (dolist (c (claims-touching graph (claim-family-parent fam)
                                             :claim key))
                   (when (and (typep c 'graph-db:edge)
                              (not (graph-db:deleted-p c))
                              (or (equalp (graph-db:from c) cid)
                                  (equalp (graph-db:to c) cid)))
                     (pushnew c out :test #'eq)))))
             *claim-families*)
    out))

(defun %claim-link-class-for (claim)
  (maphash (lambda (name fam)
             (declare (ignore name))
             (when (and (claim-family-link fam)
                        (typep claim (claim-family-parent fam)))
               (return-from %claim-link-class-for
                 (values fam
                         (find (claim-relation claim)
                               (claim-link-classes (claim-family-parent fam))
                               :key #'claim-link-relation
                               :test #'string=)))))
           *claim-families*))

(defun %write-remaining-versions (graph pending-versions)
  "Write PENDING-VERSIONS, a list of (edge . rest-of-history), one
transaction per version depth. Returns the number of versions written."
  (let ((written 0)
        (max-depth (reduce #'max pending-versions
                           :key (lambda (p) (length (cdr p)))
                           :initial-value 0)))
    (loop for d from 0 below max-depth do
      (graph-db:with-transaction (:graph graph)
        (dolist (pair pending-versions)
          (let ((edge (car pair))
                (vd (nth d (cdr pair))))
            (when vd
              (let ((node (car vd))
                    (next (graph-db:copy edge)))
                (%claim-copy-slots node next)
                (when (not (claim-current-p node))
                  (setf (slot-value next 'transaction-extent-sexp)
                        (slot-value node 'transaction-extent-sexp)))
                (setf (claim-carried-epoch next) (claim-commit-epoch node))
                (graph-db:update-node next graph)
                (incf written)))))))
    written))

(defun %move-vertex-claims (graph moves)
  "Move MOVES, a list of (claim from-node to-node), to link claims,
re-homing citing link claims and carrying versions and epochs (GH #636).
Returns (values moved-count rehomed-count versions-count)."
  (let ((moved 0)
        (rehomed 0)
        (pending-versions nil)
        (moved-map (make-hash-table :test 'equalp))
        (link-classes nil))
    (dolist (m moves)
      (multiple-value-bind (fam lc) (%claim-link-class-for (first m))
        (declare (ignore fam))
        (when lc (pushnew lc link-classes :test #'eq))))
    (let ((*migrating-link-classes* link-classes)
          (graph-db::*allow-same-tx-replace* t))
      (graph-db:with-transaction (:graph graph)
        (labels ((resolve-end (node)
                   (or (gethash (graph-db:id node) moved-map) node))
                 (move-one (claim from-node to-node is-rehome)
                   (let* ((old-id (graph-db:id claim))
                          (hist (remove-if
                                 (lambda (h) (graph-db:deleted-p (car h)))
                                 (if (typep claim 'graph-db:vertex)
                                     (graph-db:vertex-history graph old-id)
                                     (graph-db:edge-history graph old-id))))
                          (v0 (car (first hist)))
                          (citers (%citing-link-claims graph claim)))
                     (multiple-value-bind (fam lc)
                         (%claim-link-class-for claim)
                       (%delete-claim-own-edges graph claim)
                       (graph-db:delete-node claim graph)
                       (let ((new-e (%make-link-claim
                                     fam lc
                                     (%claim-to-link-args
                                      graph v0 (resolve-end from-node)
                                      (resolve-end to-node) old-id))))
                         (setf (gethash old-id moved-map) new-e)
                         (if is-rehome (incf rehomed) (incf moved))
                         (when (cdr hist)
                           (push (cons new-e (cdr hist)) pending-versions))
                         (dolist (citer citers)
                           (let* ((fid (graph-db:from citer))
                                  (tid (graph-db:to citer))
                                  (cf (or (graph-db:lookup-vertex fid
                                                                  :graph graph)
                                          (graph-db:lookup-edge fid
                                                                :graph graph)))
                                  (ct (or (graph-db:lookup-vertex tid
                                                                  :graph graph)
                                          (graph-db:lookup-edge tid
                                                                :graph graph))))
                             (move-one citer
                                       (if (equalp (graph-db:from citer)
                                                   old-id)
                                           new-e cf)
                                       (if (equalp (graph-db:to citer) old-id)
                                           new-e ct)
                                       t))))))))
          (dolist (m moves)
            (destructuring-bind (claim from-node to-node) m
              (move-one claim from-node to-node nil))))))
    (let ((versions (%write-remaining-versions graph pending-versions)))
      (values moved rehomed versions))))

(defun %unfinished-link-moves (graph)
  (let ((out nil))
    (dolist (fam (%migratable-link-families graph) out)
      (let ((parent (claim-family-parent fam)))
        (dolist (lc (claim-link-classes parent))
          (let ((rel (claim-link-relation lc)))
            (dolist (c (claims-by-relation graph parent rel))
              (when (and (typep c 'graph-db:edge)
                         (slot-exists-p c 'moved-from)
                         (claim-moved-from c))
                (let* ((vhist (remove-if
                               (lambda (h) (graph-db:deleted-p (car h)))
                               (graph-db:vertex-history
                                graph (claim-moved-from c))))
                       (ehist (graph-db:edge-history
                               graph (graph-db:id c))))
                  (when (< (length ehist) (length vhist))
                    (push (cons c (nthcdr (length ehist) vhist))
                          out)))))))))))

(defun %link-claims-pending-p (graph)
  (or (not (null (%unfinished-link-moves graph)))
      (some (lambda (fam)
              (let ((parent (claim-family-parent fam)))
                (some (lambda (lc)
                        (let ((rel (claim-link-relation lc)))
                          (and (plusp (graph-db:count-index-lookup
                                       graph parent '(relation) rel))
                               (some (lambda (c)
                                       (and (typep c 'graph-db:vertex)
                                            (typep c (claim-family-binary fam))
                                            (not (graph-db:deleted-p c))
                                            (%link-thing-namespace-p
                                             (claim-object-namespace c))
                                            (not (%gone-end-p graph c :subject))
                                            (not (%gone-end-p graph c :object))))
                                     (claims-by-relation graph parent rel)))))
                      (claim-link-classes parent))))
            (%migratable-link-families graph))))

(defun move-link-claims (graph &key (limit 500))
  "Move up to LIMIT vertex claims of declared link relations in GRAPH to
link claims (GH #636, spec 5). Returns (values done-p counts)."
  (when (and (typep graph 'graph-db::peer-graph)
             (%link-claims-pending-p graph))
    (error 'migration-refused-on-peer-store
           :steps '("graph-db.spacetime/link-claims")))
  (let ((ends (unresolved-link-ends graph)))
    (when ends
      (error 'migration-unresolved-ends :ends ends)))
  (let ((versions 0)
        (unfinished (%unfinished-link-moves graph)))
    (when unfinished
      (incf versions (%write-remaining-versions graph unfinished)))
    (let ((moves nil)
          (stayed 0)
          (taken 0))
      (dolist (item (%vertex-claims-to-move graph))
        (when (>= taken limit) (return))
        (let ((claim (first item)))
          (if (or (%gone-end-p graph claim :subject)
                  (%gone-end-p graph claim :object))
              (incf stayed)
              (let ((sub (%link-end graph :subject
                                    (claim-subject-namespace claim)
                                    (claim-subject-key claim) nil nil))
                    (obj (%link-end graph :object
                                    (claim-object-namespace claim)
                                    (claim-object-key claim) nil nil)))
                (push (list claim sub obj) moves)
                (incf taken)))))
      (multiple-value-bind (moved rehomed v2)
          (if moves
              (%move-vertex-claims graph (nreverse moves))
              (values 0 0 0))
        (incf versions v2)
        (values (not (%link-claims-pending-p graph))
                (list :moved moved :rehomed rehomed
                      :versions versions :stayed stayed))))))

(graph-db:def-store-migration "graph-db.spacetime/link-claims"
  :phase :before-serving
  :fingerprint #'%link-claims-fingerprint
  :pending-p #'%link-claims-pending-p
  :run #'move-link-claims)

(graph-db:def-store-migration "graph-db.spacetime/endpoints"
  :phase :after-serving
  :after '("graph-db.spacetime/link-claims")
  :pending-p (constantly t)
  :run (lambda (graph &key (limit 500))
         (loop while (plusp (link-claim-endpoints graph :limit limit)))
         (values t nil)))
