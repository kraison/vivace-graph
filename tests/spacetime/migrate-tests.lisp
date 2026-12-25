(in-package :graph-db/spacetime-test)

(def-suite migrate-suite
  :description "Store migration primitives in spacetime (GH #636)."
  :in spacetime-suite)

(in-suite migrate-suite)

;;; Fixture: MG-FACT family with :LINKS T on *CL-GRAPH-NAME* (which
;;; already has the :CL-THINGS source CL-THING).

(def-claim-classes mg-fact :graph-db-claim-link-test :links t)
(def-claim-link mg-fact mg-knows :graph-db-claim-link-test)

(defun mg-make-vertex-claim (g sub rel obj &key (standing :observed))
  "Create a binary vertex claim of MG-FACT in G."
  (with-transaction (:graph g)
    (make-mg-fact-binary
     :graph g
     :subject-namespace :cl-things :subject-key sub
     :relation rel
     :object-namespace :cl-things :object-key obj
     :producer "p"
     :standing standing)))

(defun mg-make-link-claim (g link-fn sub rel obj
                           &key (standing :observed)
                                moved-from carried-epoch)
  "Create a link claim via LINK-FN in G."
  (with-transaction (:graph g)
    (apply link-fn
           :graph g
           :subject-namespace :cl-things :subject-key sub
           :relation rel
           :object-namespace :cl-things :object-key obj
           :producer "p"
           :standing standing
           (append (when moved-from (list :moved-from moved-from))
                   (when carried-epoch
                     (list :carried-epoch carried-epoch))))))

(test mg-link-fields-nil-on-a-native-link
  "A natively written link has NIL moved-from and carried-epoch."
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (let ((c (mg-make-link-claim g #'make-mg-knows "a" "mg-knows" "b")))
      (is (null (claim-moved-from c)))
      (is (null (claim-carried-epoch c))))))

(test mg-commit-epoch-prefers-carried
  "CLAIM-COMMIT-EPOCH answers the carried epoch on the revision it names,
else the commit epoch; a stale carried value (another revision) is not
read (GH #636 review C2)."
  (with-cl-graph (g)
    (cl-things g "a" "b" "c" "d")
    (let ((c1 (mg-make-link-claim g #'make-mg-knows "a" "mg-knows" "b"
                                  :carried-epoch (list 0 7 0)))
          (c2 (mg-make-link-claim g #'make-mg-knows "a" "mg-knows" "c"))
          (c3 (mg-make-link-claim g #'make-mg-knows "a" "mg-knows" "d"
                                  :carried-epoch (list 5 7 0))))
      (is (= 7 (claim-commit-epoch c1)))
      (is (= (graph-db:commit-epoch c2) (claim-commit-epoch c2)))
      (is (= (graph-db:commit-epoch c3) (claim-commit-epoch c3))))))

(test mg-as-of-epoch-reads-carried
  "As-of-epoch reads compare each version's CARRIED-EPOCH when present."
  (with-temp-directory (cdir)
    (with-temp-directory (gdir)
      (let* ((graph-db::*cache-enabled* nil)
             (clock (graph-db:open-system-clock (namestring cdir)))
             (g (make-graph *cl-graph-name* (namestring gdir)
                            :buffer-pool-size 1000
                            :system-clock clock)))
        (unwind-protect
             (let ((graph-db:*graph* g))
               (cl-things g "a" "b")
               (let ((c (mg-make-link-claim g #'make-mg-knows
                                            "a" "mg-knows" "b"
                                            :carried-epoch (list 0 10 0))))
                 (with-transaction (:graph g)
                   (let ((next (graph-db:copy c)))
                     (setf (claim-carried-epoch next) (list 1 20 1))
                     (graph-db:update-node next g)))
                 (is (null (claims-touching g 'mg-fact :cl-things "a"
                                            :as-of-epoch 5)))
                 (let ((at15 (claims-touching g 'mg-fact :cl-things "a"
                                              :as-of-epoch 15)))
                   (is (= 1 (length at15)))
                   (is (= 10 (claim-commit-epoch (first at15)))))
                 (let ((at25 (claims-touching g 'mg-fact :cl-things "a"
                                              :as-of-epoch 25)))
                   (is (= 1 (length at25)))
                   (is (= 20 (claim-commit-epoch (first at25)))))))
          (ignore-errors (close-graph g))
          (graph-db:close-system-clock clock)
          (collect-garbage))))))

(test mg-exemption-admits-the-first-edge
  "*MIGRATING-LINK-CLASSES* exempts creates from :relation-has-vertex-claims."
  (with-cl-graph (g)
    (cl-things g "a" "b" "c")
    (let ((rel "mg-rel-exempt"))
      (mg-make-vertex-claim g "a" rel "b")
      (let* ((link-class (create-claim-link 'mg-fact 'mg-rel-exempt))
             (link-ctor (symbol-function 'make-mg-rel-exempt)))
        (signals error
          (mg-make-link-claim g link-ctor "a" rel "c"))
        (let ((graph-db.spacetime::*migrating-link-classes*
                (list link-class)))
          (let ((edge (mg-make-link-claim g link-ctor "a" rel "c")))
            (is (typep edge link-class))))))))

(test mg-gone-end-does-not-block-the-first-edge
  "A stored vertex claim whose end was deleted does not block the first edge."
  (with-cl-graph (g)
    (destructuring-bind (a b c) (cl-things g "a" "b" "c")
      (declare (ignore a))
      (let ((rel "mg-rel-gone"))
        (mg-make-vertex-claim g "a" rel "b")
        (with-transaction (:graph g)
          (graph-db:delete-node b g))
        (let* ((link-class (create-claim-link 'mg-fact 'mg-rel-gone))
               (link-ctor (symbol-function 'make-mg-rel-gone)))
          (let ((edge (mg-make-link-claim g link-ctor "a" rel "c")))
            (is (typep edge link-class)))
          ;; A new vertex claim of the relation is still refused.
          (signals error
            (mg-make-vertex-claim g "a" rel "c")))))))

(test mg-moved-claim-finds-the-edge
  "MOVED-CLAIM and RESOLVE-MOVED-NODE resolve a moved vertex id to its edge."
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (let* ((v (mg-make-vertex-claim g "a" "mg-knows-m" "b"))
           (old-id (graph-db:id v)))
      (create-claim-link 'mg-fact 'mg-knows-m)
      (with-transaction (:graph g)
        (graph-db:delete-node v g))
      (let ((edge (mg-make-link-claim g (symbol-function 'make-mg-knows-m)
                                      "a" "mg-knows-m" "b"
                                      :moved-from old-id)))
        (let ((found (moved-claim g old-id))
              (resolved (graph-db:resolve-moved-node g old-id)))
          (is (not (null found)))
          (is (equalp (graph-db:id edge) (graph-db:id found)))
          (is (not (null resolved)))
          (is (equalp (graph-db:id edge) (graph-db:id resolved))))
        (is (null (moved-claim g (uuid:uuid-to-byte-array
                                  (uuid:make-v4-uuid)))))))))

(test mg-never-made-end-still-blocks-the-first-edge
  "A stored vertex claim whose object thing was never made still holds
the relation the other way (answer 3): the first edge is refused."
  (with-cl-graph (g)
    (cl-things g "a" "c")
    (let ((rel "mg-rel-never"))
      (mg-make-vertex-claim g "a" rel "never-made")
      (let ((link-ctor (progn (create-claim-link 'mg-fact 'mg-rel-never)
                              (symbol-function 'make-mg-rel-never))))
        (signals claim-representation-violation
          (mg-make-link-claim g link-ctor "a" rel "c"))))))

(def-claim-classes mg-bounded :graph-db-claim-link-test
  :links t :keep-revisions 1)

(defun mg-reader-answers (g rel)
  "What the claim readers answer for REL in G: identity keys and
currency by subject \"a\", by object for each thing, current only, and
all."
  (flet ((rows (claims)
           (sort (mapcar (lambda (c)
                           (list (claim-identity-key c)
                                 (and (claim-current-p c) t)))
                         claims)
                 #'string< :key #'first)))
    (list (rows (claims-touching g 'mg-fact :cl-things "a"
                                 :relation rel))
          (rows (claims-touching g 'mg-fact :cl-things "a"
                                 :relation rel :current t))
          (loop for k in '("b" "c" "d")
                collect (rows (claims-touching g 'mg-fact :cl-things k
                                               :role :object
                                               :relation rel))))))

(test mg-moves-current-retracted-and-history
  "Moves current, retracted, and multi-version claims to link claims."
  (with-cl-graph (g)
    (let ((graph-db::*cache-enabled* nil))
      (cl-things g "a" "b" "c" "d")
      (let* ((rel "mg-rel-hist")
             (c-cur (mg-make-vertex-claim g "a" rel "b"))
             (c-ret (mg-make-vertex-claim g "a" rel "c"))
             (c-ver (mg-make-vertex-claim g "a" rel "d" :standing :observed)))
        (with-transaction (:graph g)
          (retract-claim c-ret))
        (with-transaction (:graph g)
          (let ((v2 (graph-db:copy c-ver)))
            (setf (claim-standing v2) :inferred)
            (graph-db:update-node v2 g)))
        (with-transaction (:graph g)
          (let ((v3 (graph-db:copy (graph-db:lookup-vertex (graph-db:id c-ver)
                                                           :graph g))))
            (setf (claim-standing v3) :asserted)
            (graph-db:update-node v3 g)))
        (let ((k-cur (claim-identity-key c-cur))
              (k-ret (claim-identity-key c-ret))
              (k-ver (claim-identity-key c-ver))
              ;; Each old version's stamp and epoch, newest first.
              (old-versions
                (mapcar (lambda (h)
                          (list (claim-version-stamp (car h))
                                (claim-commit-epoch (car h))
                                (claim-transaction-extent-sexp (car h))))
                        (graph-db:vertex-history g (graph-db:id c-ver))))
              (old-ret-period (claim-transaction-extent-sexp
                               (graph-db:lookup-vertex (graph-db:id c-ret)
                                                       :graph g)))
              (readers-before (mg-reader-answers g rel)))
          (create-claim-link 'mg-fact 'mg-rel-hist)
          (multiple-value-bind (done counts)
              (move-link-claims g)
            (is (eq t done))
            (is (= 3 (getf counts :moved)))
            (is (= 0 (getf counts :stayed))))
          (is (null (remove-if-not
                     (lambda (c) (typep c 'graph-db:vertex))
                     (claims-by-relation g 'mg-fact rel))))
          (let ((e-cur (claim-by-identity-key g k-cur))
                (e-ret (claim-by-identity-key g k-ret))
                (e-ver (claim-by-identity-key g k-ver)))
            (is (typep e-cur 'graph-db:edge))
            (is (typep e-ret 'graph-db:edge))
            (is (typep e-ver 'graph-db:edge))
            (is (claim-current-p e-cur))
            (is (not (claim-current-p e-ret)))
            (is (claim-current-p e-ver))
            (let ((hist (graph-db:edge-history g (graph-db:id e-ver))))
              (is (= 3 (length hist)))
              ;; EDGE-HISTORY is newest first, as VERTEX-HISTORY is.
              (is (equal '(:asserted :inferred :observed)
                         (mapcar (lambda (h) (claim-standing (car h)))
                                 hist)))
              (is (equal (prin1-to-string old-versions)
                         (prin1-to-string
                          (mapcar (lambda (h)
                                    (list (claim-version-stamp (car h))
                                          (claim-commit-epoch (car h))
                                          (claim-transaction-extent-sexp
                                           (car h))))
                                  hist)))))
            (is (string= (prin1-to-string old-ret-period)
                         (prin1-to-string
                          (claim-transaction-extent-sexp e-ret))))
            ;; The readers answer as before the move.
            (is (equal readers-before (mg-reader-answers g rel)))))))))

(test mg-two-nodes-on-one-key
  "Two nodes on one identity key (retracted + current) each move to an edge."
  (with-cl-graph (g)
    (let ((graph-db::*cache-enabled* nil))
      (cl-things g "a" "b")
      (let* ((rel "mg-rel-two")
             (c1 (mg-make-vertex-claim g "a" rel "b")))
        (with-transaction (:graph g)
          (retract-claim c1))
        (let ((c2 (with-transaction (:graph g)
                    (make-mg-fact-binary
                     :graph g
                     :subject-namespace :cl-things :subject-key "a"
                     :relation rel
                     :object-namespace :cl-things :object-key "b"
                     :producer "p2" :standing :observed))))
          (create-claim-link 'mg-fact 'mg-rel-two)
          (move-link-claims g)
          (let ((all (claims-by-relation g 'mg-fact rel)))
            (is (= 2 (length all)))
            (is (every (lambda (c) (typep c 'graph-db:edge)) all))
            (is (= 1 (count-if #'claim-current-p all)))
            (is (= 1 (count-if-not #'claim-current-p all)))))))))

(test mg-citation-is-rehomed
  "A link claim ending at a moved claim is re-homed to the new edge."
  (with-cl-graph (g)
    (let ((graph-db::*cache-enabled* nil))
      (cl-things g "a" "b")
      (let* ((rel "mg-rel-cite-target")
             (target (mg-make-vertex-claim g "a" rel "b"))
             (tkey (claim-identity-key target))
             (citing (with-transaction (:graph g)
                       (make-mg-knows
                        :graph g
                        :subject-namespace :cl-things :subject-key "a"
                        :relation "mg-knows"
                        :object-namespace :claim :object-key tkey
                        :producer "p" :standing :observed))))
        (declare (ignore citing))
        (create-claim-link 'mg-fact 'mg-rel-cite-target)
        (multiple-value-bind (done counts)
            (move-link-claims g)
          (is (eq t done))
          (is (= 1 (getf counts :rehomed))))
        (let ((new-target (claim-by-identity-key g tkey))
              (new-citing (first (claims-by-relation g 'mg-fact "mg-knows"))))
          (is (typep new-target 'graph-db:edge))
          (is (typep new-citing 'graph-db:edge))
          (is (equalp (graph-db:id new-target)
                      (graph-db:to new-citing))))))))

(test mg-citation-of-a-citation
  "A link claim ending at a re-homed link claim is also re-homed."
  (with-cl-graph (g)
    (let ((graph-db::*cache-enabled* nil))
      (cl-things g "a" "b")
      (let* ((rel "mg-rel-cite2")
             (target (mg-make-vertex-claim g "a" rel "b"))
             (tkey (claim-identity-key target))
             (c1 (with-transaction (:graph g)
                   (make-mg-knows
                    :graph g
                    :subject-namespace :cl-things :subject-key "a"
                    :relation "mg-knows"
                    :object-namespace :claim :object-key tkey
                    :producer "p" :standing :observed)))
             (c1key (claim-identity-key c1))
             (c2 (with-transaction (:graph g)
                   (make-mg-knows
                    :graph g
                    :subject-namespace :cl-things :subject-key "a"
                    :relation "mg-knows"
                    :object-namespace :claim :object-key c1key
                    :producer "p" :standing :observed))))
        (declare (ignore c2))
        (create-claim-link 'mg-fact 'mg-rel-cite2)
        (multiple-value-bind (done counts)
            (move-link-claims g)
          (is (eq t done))
          (is (= 2 (getf counts :rehomed))))
        (let ((new-target (claim-by-identity-key g tkey))
              (new-c1 (claim-by-identity-key g c1key)))
          (is (typep new-target 'graph-db:edge))
          (is (typep new-c1 'graph-db:edge))
          (is (equalp (graph-db:id new-target) (graph-db:to new-c1)))
          (let ((new-c2 (find-if (lambda (c)
                                   (string= c1key (claim-object-key c)))
                                 (claims-by-relation g 'mg-fact "mg-knows"))))
            (is (typep new-c2 'graph-db:edge))
            (is (equalp (graph-db:id new-c1) (graph-db:to new-c2)))))))))

(test mg-own-edges-go
  "Moving deletes the old vertex's subject-of, object-of, producer-of edges."
  (with-cl-graph (g)
    (let ((graph-db::*cache-enabled* nil))
      (cl-things g "a" "b")
      (let* ((rel "mg-rel-edges")
             (v (mg-make-vertex-claim g "a" rel "b"))
             (vid (graph-db:id v)))
        (with-transaction (:graph g)
          (link-claim-endpoints g))
        (create-claim-link 'mg-fact 'mg-rel-edges)
        (move-link-claims g)
        (is (null (graph-db:incoming-edges v :graph g)))
        (is (null (graph-db:outgoing-edges v :graph g)))))))

(test mg-unresolved-ends-refuse-and-write-nothing
  "Unresolved ends are listed and refuse the move without writing."
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (let ((rel "mg-rel-unres"))
      (mg-make-vertex-claim g "a" rel "missing-b")
      (create-claim-link 'mg-fact 'mg-rel-unres)
      (let ((ends (unresolved-link-ends g)))
        (is (= 1 (length ends)))
        (is (eq :none (getf (first ends) :reason)))
        (is (string= "missing-b" (getf (first ends) :key))))
      (signals migration-unresolved-ends
        (move-link-claims g))
      (is (= 1 (length (remove-if-not
                        (lambda (c) (typep c 'graph-db:vertex))
                        (claims-by-relation g 'mg-fact rel))))))))

(test mg-gone-ends-stay
  "Claims with gone ends stay vertex claims and are counted :stayed."
  (with-cl-graph (g)
    (destructuring-bind (a b) (cl-things g "a" "b")
      (declare (ignore a))
      (let ((rel "mg-rel-gone-stay"))
        (mg-make-vertex-claim g "a" rel "b")
        (with-transaction (:graph g)
          (graph-db:delete-node b g))
        (create-claim-link 'mg-fact 'mg-rel-gone-stay)
        (is (null (unresolved-link-ends g)))
        (multiple-value-bind (done counts)
            (move-link-claims g)
          (is (eq t done))
          (is (= 0 (getf counts :moved)))
          (is (= 1 (getf counts :stayed))))))))

(test mg-value-objects-stay
  "Value objects under a link relation's name stay vertex claims."
  (with-cl-graph (g)
    (cl-things g "a")
    (let ((rel "mg-rel-val"))
      (with-transaction (:graph g)
        (make-mg-fact-binary
         :graph g
         :subject-namespace :cl-things :subject-key "a"
         :relation rel
         :object-namespace :literal :object-key "42"
         :producer "p" :standing :observed))
      (create-claim-link 'mg-fact 'mg-rel-val)
      (is (null (unresolved-link-ends g)))
      (multiple-value-bind (done counts)
          (move-link-claims g)
        (is (eq t done))
        (is (= 0 (getf counts :moved)))
        (is (typep (first (claims-by-relation g 'mg-fact rel))
                   'graph-db:vertex))))))

(test mg-bounded-keep-revisions
  "Bounded :keep-revisions starts the link at the retained revision."
  (with-cl-graph (g)
    (let ((graph-db::*cache-enabled* nil))
      (cl-things g "a" "b")
      (let* ((rel "mg-rel-bounded")
             (c (with-transaction (:graph g)
                  (make-mg-bounded-binary
                   :graph g
                   :subject-namespace :cl-things :subject-key "a"
                   :relation rel
                   :object-namespace :cl-things :object-key "b"
                   :producer "p" :standing :observed))))
        (with-transaction (:graph g)
          (let ((v2 (graph-db:copy c)))
            (setf (claim-standing v2) :inferred)
            (graph-db:update-node v2 g)))
        (let ((oldest (graph-db::revision
                       (car (car (last (graph-db:vertex-history
                                        g (graph-db:id c))))))))
          (create-claim-link 'mg-bounded 'mg-rel-bounded)
          (move-link-claims g)
          (let ((edge (first (claims-by-relation g 'mg-bounded rel))))
            (is (typep edge 'graph-db:edge))
            ;; The link's oldest version carries the oldest retained
            ;; revision as its place in the old history.
            (is (= oldest
                   (graph-db.spacetime::%version-revision
                    (car (car (last (graph-db:edge-history
                                     g (graph-db:id edge))))))))))))))

(test mg-interrupted-and-resumed
  "An interrupted move resumes and writes every version once, in order."
  (with-cl-graph (g)
    (let ((graph-db::*cache-enabled* nil))
      (cl-things g "a" "b")
      (let* ((rel "mg-rel-resume")
             (c (mg-make-vertex-claim g "a" rel "b" :standing :observed)))
        (with-transaction (:graph g)
          (let ((v2 (graph-db:copy c)))
            (setf (claim-standing v2) :inferred)
            (graph-db:update-node v2 g)))
        (create-claim-link 'mg-fact 'mg-rel-resume)
        ;; The create commits, then a hook signals: the versions after
        ;; it are never written (spec 5.6).
        (let ((tx-count 0))
          (let ((graph-db:*after-commit-hooks*
                  (cons (lambda (tx)
                          (declare (ignore tx))
                          (when (= (incf tx-count) 1)
                            (error "simulated crash")))
                        graph-db:*after-commit-hooks*)))
            (ignore-errors (move-link-claims g))))
        (let ((edge (first (claims-by-relation g 'mg-fact rel))))
          (is (typep edge 'graph-db:edge))
          (is (= 1 (length (graph-db:edge-history g (graph-db:id edge))))))
        (move-link-claims g)
        (let* ((edge (first (claims-by-relation g 'mg-fact rel)))
               (hist (graph-db:edge-history g (graph-db:id edge))))
          (is (= 2 (length hist)))
          ;; Newest first.
          (is (equal '(:inferred :observed)
                     (mapcar (lambda (h) (claim-standing (car h)))
                             hist))))))))

(test mg-peer-store-refused
  "A peer-graph with work signals MIGRATION-REFUSED-ON-PEER-STORE."
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (mg-make-vertex-claim g "a" "mg-rel-peer" "b")
    (create-claim-link 'mg-fact 'mg-rel-peer)
    (change-class g 'graph-db::peer-graph)
    (signals migration-refused-on-peer-store
      (move-link-claims g))))

(test mg-epochs-carried
  "Each moved version's CLAIM-COMMIT-EPOCH equals the old version's."
  (with-temp-directory (cdir)
    (with-temp-directory (gdir)
      (let* ((graph-db::*cache-enabled* nil)
             (clock (graph-db:open-system-clock (namestring cdir)))
             (g (make-graph *cl-graph-name* (namestring gdir)
                            :buffer-pool-size 1000
                            :system-clock clock)))
        (unwind-protect
             (let ((graph-db:*graph* g))
               (cl-things g "a" "b")
               (let ((c (mg-make-vertex-claim g "a" "mg-rel-ep" "b")))
                 (let ((ep1 (claim-commit-epoch c)))
                   (with-transaction (:graph g)
                     (let ((v2 (graph-db:copy c)))
                       (setf (claim-standing v2) :inferred)
                       (graph-db:update-node v2 g)))
                   (let ((ep2 (claim-commit-epoch
                               (graph-db:lookup-vertex (graph-db:id c)
                                                       :graph g))))
                     (create-claim-link 'mg-fact 'mg-rel-ep)
                     (move-link-claims g)
                     (let* ((edge (first (claims-by-relation g 'mg-fact
                                                             "mg-rel-ep")))
                            (hist (graph-db:edge-history g (graph-db:id edge))))
                       (is (= 2 (length hist)))
                       ;; Newest first.
                       (is (= ep2 (claim-commit-epoch (car (first hist)))))
                       (is (= ep1 (claim-commit-epoch
                                   (car (second hist))))))))))
          (ignore-errors (close-graph g))
          (graph-db:close-system-clock clock)
          (collect-garbage))))))

(test mg-old-id-resolves
  "RESOLVE-MOVED-NODE resolves the old vertex id after move-link-claims."
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (let* ((v (mg-make-vertex-claim g "a" "mg-rel-id" "b"))
           (old-id (graph-db:id v)))
      (create-claim-link 'mg-fact 'mg-rel-id)
      (move-link-claims g)
      (let ((edge (graph-db:resolve-moved-node g old-id)))
        (is (typep edge 'graph-db:edge))))))

(test mg-later-link-declaration-is-pending-again
  "Declaring a new link relation makes the step pending again."
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (mg-make-vertex-claim g "a" "mg-rel-later" "b")
    (graph-db:migrate-store g)
    (is (null (graph-db::pending-store-migrations g)))
    (create-claim-link 'mg-fact 'mg-rel-later)
    (is (not (null (graph-db::pending-store-migrations g))))
    (graph-db:migrate-store g)
    (is (null (graph-db::pending-store-migrations g)))))

(test mg-sweep-step-links-endpoints
  "The endpoints sweep step links pending endpoints."
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (let ((graph-db.spacetime:*link-claims-at-write* nil))
      (mg-make-vertex-claim g "a" "mg-rel-sweep" "b"))
    (let ((step (find "graph-db.spacetime/endpoints"
                      (graph-db:store-migration-order)
                      :key #'graph-db::store-migration-name
                      :test #'string=)))
      (is (not (null step)))
      (funcall (graph-db::store-migration-run step) g)
      (is (= 0 (link-claim-endpoints g))))))

(test mg-citation-and-its-claim-in-one-batch
  "A claim and a claim that cites it, both moved in one batch with the
citation met first: the citation is created at the cited claim's new
edge (Review focus 2)."
  (with-cl-graph (g)
    (let ((graph-db::*cache-enabled* nil))
      (cl-things g "a" "b")
      (let* ((target (mg-make-vertex-claim g "a" "mg-z-target" "b"))
             (key (claim-identity-key target)))
        ;; The citation's relation sorts first, so it is met first.
        (with-transaction (:graph g)
          (make-mg-fact-binary
           :graph g :subject-namespace :cl-things :subject-key "a"
           :relation "mg-a-cites" :object-namespace :claim
           :object-key key :producer "p" :standing :observed))
        (create-claim-link 'mg-fact 'mg-z-target)
        (create-claim-link 'mg-fact 'mg-a-cites)
        (multiple-value-bind (done counts) (move-link-claims g)
          (is (eq t done))
          (is (= 2 (getf counts :moved))))
        (let ((moved-target (claim-by-identity-key g key))
              (citation (first (claims-by-relation g 'mg-fact
                                                   "mg-a-cites"))))
          (is (typep moved-target 'graph-db:edge))
          (is (typep citation 'graph-db:edge))
          (is (equalp (graph-db:id moved-target)
                      (graph-db:to citation))))))))

;;; From the whole-branch review (GH #636).

(defmacro with-mg-clock-graph ((g) &body body)
  "A fresh graph on a system clock of its own, for epoch reads."
  (let ((cdir (gensym "CDIR")) (gdir (gensym "GDIR")) (clock (gensym)))
    `(with-temp-directory (,cdir)
       (with-temp-directory (,gdir)
         (let* ((graph-db::*cache-enabled* nil)
                (,clock (graph-db:open-system-clock (namestring ,cdir)))
                (,g (make-graph *cl-graph-name* (namestring ,gdir)
                                :buffer-pool-size 1000
                                :system-clock ,clock)))
           (unwind-protect (let ((graph-db:*graph* ,g)) ,@body)
             (ignore-errors (close-graph ,g))
             (graph-db:close-system-clock ,clock)
             (collect-garbage)))))))

(test mg-native-write-after-a-move-has-its-own-epoch
  "A write to a moved claim after the move answers its own epoch, and an
epoch read between the move's versions and that write answers the
moved version (review C2)."
  (with-mg-clock-graph (g)
    (cl-things g "a" "b")
    (let* ((c (mg-make-vertex-claim g "a" "mg-rel-after" "b"))
           (key (claim-identity-key c))
           (e1 (claim-commit-epoch c)))
      (create-claim-link 'mg-fact 'mg-rel-after)
      (move-link-claims g)
      (with-transaction (:graph g)
        (retract-claim (claim-by-identity-key g key)))
      (let* ((head (claim-by-identity-key g key))
             (e-retract (graph-db:commit-epoch head)))
        (is (not (claim-current-p head)))
        (is (= e-retract (claim-commit-epoch head)))
        (is (< e1 e-retract))
        (let ((between (claims-touching g 'mg-fact :cl-things "a"
                                        :relation "mg-rel-after"
                                        :as-of-epoch (1- e-retract))))
          (is (= 1 (length between)))
          (is (claim-current-p (first between))))))))

(test mg-link-claim-with-both-ends-moving
  "A link claim whose two ends are both moved in one batch is written
again once, at both new edges (review I1)."
  (with-cl-graph (g)
    (let ((graph-db::*cache-enabled* nil))
      (cl-things g "a" "b")
      (let* ((s (mg-make-vertex-claim g "a" "mg-ends-s" "b"))
             (o (mg-make-vertex-claim g "a" "mg-ends-o" "b"))
             (s-key (claim-identity-key s))
             (o-key (claim-identity-key o)))
        (create-claim-link 'mg-fact 'mg-ends-l)
        (with-transaction (:graph g)
          (make-claim 'mg-fact :graph g
                      :subject-namespace :claim :subject-key s-key
                      :relation "mg-ends-l"
                      :object-namespace :claim :object-key o-key
                      :producer "p" :standing :observed))
        (create-claim-link 'mg-fact 'mg-ends-s)
        (create-claim-link 'mg-fact 'mg-ends-o)
        (multiple-value-bind (done counts) (move-link-claims g)
          (is (eq t done))
          (is (= 2 (getf counts :moved)))
          (is (= 1 (getf counts :rehomed))))
        (let ((l (first (claims-by-relation g 'mg-fact "mg-ends-l"))))
          (is (typep l 'graph-db:edge))
          (is (= 1 (length (claims-by-relation g 'mg-fact "mg-ends-l"))))
          (is (equalp (graph-db:id (claim-by-identity-key g s-key))
                      (graph-db:from l)))
          (is (equalp (graph-db:id (claim-by-identity-key g o-key))
                      (graph-db:to l))))))))

(test mg-rehome-keeps-the-first-moved-from
  "A citation moved in one batch and written again in the next keeps the
vertex id it had first, so that id still resolves (review I2)."
  (with-cl-graph (g)
    (let ((graph-db::*cache-enabled* nil))
      (cl-things g "a" "b")
      (let* ((target (mg-make-vertex-claim g "a" "mg-z-t" "b"))
             (key (claim-identity-key target))
             (citation
               (with-transaction (:graph g)
                 (make-mg-fact-binary
                  :graph g :subject-namespace :cl-things :subject-key "a"
                  :relation "mg-a-n" :object-namespace :claim
                  :object-key key :producer "p" :standing :observed)))
             (first-id (graph-db:id citation)))
        (create-claim-link 'mg-fact 'mg-z-t)
        (create-claim-link 'mg-fact 'mg-a-n)
        ;; One claim a batch: the citation (its relation sorts first),
        ;; then its target, which writes the citation again.
        (move-link-claims g :limit 1)
        (let ((found (moved-claim g first-id)))
          (is (typep found 'graph-db:edge))
          (is (equalp (graph-db:id (claim-by-identity-key g key))
                      (graph-db:to found))))))))

(test mg-bounded-resume-loses-no-version
  "A move with a bounded chain, stopped after its create, is finished by
a rerun with its newest version (review I3)."
  (with-cl-graph (g)
    (let ((graph-db::*cache-enabled* nil))
      (cl-things g "a" "b")
      (let* ((rel "mg-rel-bounded-resume")
             (c (with-transaction (:graph g)
                  (make-mg-bounded-binary
                   :graph g
                   :subject-namespace :cl-things :subject-key "a"
                   :relation rel
                   :object-namespace :cl-things :object-key "b"
                   :producer "p" :standing :observed))))
        (dolist (standing '(:inferred :asserted))
          (with-transaction (:graph g)
            (let ((v (graph-db:copy (graph-db:lookup-vertex
                                     (graph-db:id c) :graph g))))
              (setf (claim-standing v) standing)
              (graph-db:update-node v g))))
        (create-claim-link 'mg-bounded 'mg-rel-bounded-resume)
        (let ((n 0))
          (let ((graph-db:*after-commit-hooks*
                  (cons (lambda (tx)
                          (declare (ignore tx))
                          (when (= (incf n) 1)
                            (error "simulated crash")))
                        graph-db:*after-commit-hooks*)))
            (ignore-errors (move-link-claims g))))
        (move-link-claims g)
        (let ((edge (first (claims-by-relation g 'mg-bounded rel))))
          (is (typep edge 'graph-db:edge))
          (is (eq :asserted (claim-standing edge))))))))

(test mg-a-reaped-read-stays-reaped
  "An epoch read older than the oldest retained version answers as it
did before the move (review I3)."
  (with-mg-clock-graph (g)
    (cl-things g "a" "b")
    (let* ((rel "mg-rel-reaped")
           (c (with-transaction (:graph g)
                (make-mg-bounded-binary
                 :graph g
                 :subject-namespace :cl-things :subject-key "a"
                 :relation rel
                 :object-namespace :cl-things :object-key "b"
                 :producer "p" :standing :observed)))
           (e1 (claim-commit-epoch c)))
      (dolist (standing '(:inferred :asserted))
        (with-transaction (:graph g)
          (let ((v (graph-db:copy (graph-db:lookup-vertex
                                   (graph-db:id c) :graph g))))
            (setf (claim-standing v) standing)
            (graph-db:update-node v g))))
      (flet ((answer ()
               (let ((r (claims-touching g 'mg-bounded :cl-things "a"
                                         :relation rel :as-of-epoch e1)))
                 (mapcar (lambda (x)
                           (if (reaped-claim-p x) :reaped
                               (claim-standing x)))
                         r))))
        (let ((before (answer)))
          (create-claim-link 'mg-bounded 'mg-rel-reaped)
          (move-link-claims g)
          (is (equal before (answer))))))))

(test mg-a-gone-subject-stays
  "A claim whose subject thing was deleted after the claim named it
stays a vertex claim, as one whose object was (answer 6)."
  (with-cl-graph (g)
    (destructuring-bind (a b) (cl-things g "a" "b")
      (declare (ignore b))
      (let ((rel "mg-rel-gone-subject"))
        (mg-make-vertex-claim g "a" rel "b")
        (with-transaction (:graph g)
          (graph-db:delete-node a g))
        (create-claim-link 'mg-fact 'mg-rel-gone-subject)
        (is (null (unresolved-link-ends g)))
        (multiple-value-bind (done counts) (move-link-claims g)
          (is (eq t done))
          (is (= 1 (getf counts :stayed))))))))

(test mg-an-unresolved-subject-is-listed
  "A subject never made is listed by its role and refuses the move."
  (with-cl-graph (g)
    (cl-things g "b")
    (let ((rel "mg-rel-no-subject"))
      (mg-make-vertex-claim g "nobody" rel "b")
      (create-claim-link 'mg-fact 'mg-rel-no-subject)
      (let ((ends (unresolved-link-ends g)))
        (is (= 1 (length ends)))
        (is (eq :subject (getf (first ends) :role)))
        (is (string= "nobody" (getf (first ends) :key)))
        (is (eq :none (getf (first ends) :reason))))
      (signals migration-unresolved-ends (move-link-claims g)))))

(test mg-migration-conditions-report-what-they-carry
  "The two refusals' reports name what they carry."
  (is (search "1 unresolved"
              (princ-to-string
               (make-condition 'migration-unresolved-ends
                               :ends (list (list :key "k"))))))
  (is (search "graph-db.spacetime/link-claims"
              (princ-to-string
               (make-condition 'migration-refused-on-peer-store
                               :steps '("graph-db.spacetime/link-claims"))))))
