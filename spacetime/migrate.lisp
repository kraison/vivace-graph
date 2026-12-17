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
  "The node NS and KEY resolve to in GRAPH, or NIL and why: :NONE,
:AMBIGUOUS or :ANOTHER-STORE.  A :CLAIM key resolves current over
retracted, as PREMISES-OF does (GH #636, spec 5.2)."
  (if (eq ns :claim)
      (let ((c (claim-by-identity-key graph key)))
        (if c (values c nil) (values nil :none)))
      (let ((cands (remove-if #'graph-db:deleted-p
                              (%same-store-candidates graph ns key nil))))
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

(defun %versions-of-id (graph id)
  "The retained versions of node ID in GRAPH, a vertex or an edge,
oldest first, its deletion left out (GH #636, spec 5.3)."
  (reverse
   (loop for (v . nil) in (or (graph-db:vertex-history graph id)
                              (graph-db:edge-history graph id))
         unless (graph-db:deleted-p v) collect v)))

(defun %version-slot-args (version link-class)
  "VERSION's stored slot values that LINK-CLASS also stores, as
constructor keywords: every claim slot, a family's own included,
but not the two a move sets itself (GH #636, spec 5.3)."
  (let ((wanted (graph-db::data-slots (find-class link-class))))
    (loop for slot in (graph-db::data-slots (class-of version))
          when (and (member slot wanted)
                    (not (member slot '(moved-from carried-epoch)))
                    (slot-boundp version slot))
            nconc (list (intern (symbol-name slot) :keyword)
                        (slot-value version slot)))))

(defun %claim-to-link-args (graph version link-class from-node to-node
                            moved-from)
  "%MAKE-LINK-CLAIM's arguments for the link a move creates from
VERSION, the oldest retained one: its slots, revision and epoch."
  (list* :graph graph
         :subject-node from-node
         :object-node to-node
         :moved-from moved-from
         :carried-epoch (claim-commit-epoch version)
         :revision (graph-db::revision version)
         (%version-slot-args version link-class)))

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
  "Write PENDING-VERSIONS, a list of (edge . later-versions oldest
first), one transaction per version depth, each through UPDATE-NODE
so its own stamps stay (GH #636, spec 5.3).  Returns how many."
  (let ((written 0)
        (max-depth (reduce #'max pending-versions
                           :key (lambda (p) (length (cdr p)))
                           :initial-value 0)))
    (loop for d from 0 below max-depth do
      (graph-db:with-transaction (:graph graph)
        (dolist (pair pending-versions)
          (let ((version (nth d (cdr pair))))
            (when version
              (let* ((edge (graph-db:lookup-edge (graph-db:id (car pair))
                                                 :graph graph))
                     (next (graph-db:copy edge)))
                (dolist (slot (graph-db::data-slots (class-of version)))
                  (when (and (slot-exists-p next slot)
                             (not (member slot '(moved-from carried-epoch)))
                             (slot-boundp version slot))
                    (setf (slot-value next slot)
                          (slot-value version slot))))
                (setf (claim-carried-epoch next)
                      (claim-commit-epoch version))
                (graph-db:update-node next graph)
                (incf written)))))))
    written))

(defun %order-moves-by-rank (moves)
  "MOVES, (claim from-node to-node) each, with every claim after any
claim of MOVES it ends at: a claim about a claim moved in the same
transaction is created at its end's new edge, never re-homed from an
edge with no committed history (GH #636, spec 5.4)."
  (let ((pending (make-hash-table :test 'equalp))
        (out '()))
    (dolist (m moves)
      (setf (gethash (graph-db:id (first m)) pending) m))
    (labels ((visit (m)
               (let ((id (graph-db:id (first m))))
                 (when (gethash id pending)
                   (remhash id pending)
                   (dolist (end (rest m))
                     (let ((dep (and end
                                     (gethash (graph-db:id end) pending))))
                       (when dep (visit dep))))
                   (push m out)))))
      (dolist (m moves) (visit m)))
    (nreverse out)))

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
                          (hist (%versions-of-id graph old-id))
                          (v0 (first hist))
                          (citers (%citing-link-claims graph claim)))
                     (multiple-value-bind (fam lc)
                         (%claim-link-class-for claim)
                       (%delete-claim-own-edges graph claim)
                       (graph-db:delete-node claim graph)
                       (let ((new-e (%make-link-claim
                                     fam lc
                                     (%claim-to-link-args
                                      graph v0 lc (resolve-end from-node)
                                      (resolve-end to-node) old-id))))
                         ;; A period that predates the axis stays NIL:
                         ;; the constructor would stamp it now.
                         (unless (claim-transaction-extent-sexp v0)
                           (setf (claim-transaction-extent-sexp new-e) nil))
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
          (dolist (m (%order-moves-by-rank moves))
            (destructuring-bind (claim from-node to-node) m
              (move-one claim from-node to-node nil))))))
    (let ((versions (%write-remaining-versions graph pending-versions)))
      (values moved rehomed versions))))

(defun %unfinished-link-moves (graph
                               &optional
                                 (families (%migratable-link-families graph)))
  "(edge . versions still to write) for each link claim of FAMILIES whose
move stopped part-way (GH #636, spec 5.6)."
  (let ((out nil))
    (dolist (fam families out)
      (let ((parent (claim-family-parent fam)))
        (dolist (lc (claim-link-classes parent))
          (let ((rel (claim-link-relation lc)))
            (dolist (c (claims-by-relation graph parent rel))
              (when (and (typep c 'graph-db:edge)
                         (slot-exists-p c 'moved-from)
                         (claim-moved-from c))
                (let ((vhist (%versions-of-id graph (claim-moved-from c)))
                      (ehist (%versions-of-id graph (graph-db:id c))))
                  (when (< (length ehist) (length vhist))
                    (push (cons c (nthcdr (length ehist) vhist))
                          out)))))))))))

(defun %link-claims-pending-p (graph)
  "True when GRAPH holds a claim the link-claims step would move, an end
gone aside, or a move left unfinished (GH #636, spec 5.1, 5.6)."
  (or (not (null (%unfinished-link-moves graph)))
      (some (lambda (item)
              (let ((c (first item)))
                (not (or (%gone-end-p graph c :subject)
                         (%gone-end-p graph c :object)))))
            (%vertex-claims-to-move graph))))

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
              (let ((sub (%end-resolution-status
                          graph (claim-subject-namespace claim)
                          (claim-subject-key claim)))
                    (obj (%end-resolution-status
                          graph (claim-object-namespace claim)
                          (claim-object-key claim))))
                (push (list claim sub obj) moves)
                (incf taken)))))
      (multiple-value-bind (moved rehomed v2)
          (if moves
              (%move-vertex-claims graph (nreverse moves))
              (values 0 0 0))
        (incf versions v2)
        ;; Gone-end claims are seen by every call; the last call, which
        ;; scans them all, reports them, so MIGRATE-STORE's sum is right.
        (let ((done (not (%link-claims-pending-p graph))))
          (values done
                  (list :moved moved :rehomed rehomed :versions versions
                        :stayed (if done stayed 0))))))))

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
