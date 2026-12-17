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
  "CLAIM-COMMIT-EPOCH answers CARRIED-EPOCH when set, else commit-epoch."
  (with-cl-graph (g)
    (cl-things g "a" "b" "c")
    (let ((c1 (mg-make-link-claim g #'make-mg-knows "a" "mg-knows" "b"
                                  :carried-epoch 7))
          (c2 (mg-make-link-claim g #'make-mg-knows "a" "mg-knows" "c")))
      (is (= 7 (claim-commit-epoch c1)))
      (is (= (graph-db:commit-epoch c2) (claim-commit-epoch c2))))))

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
                                            :carried-epoch 10)))
                 (with-transaction (:graph g)
                   (let ((next (graph-db:copy c)))
                     (setf (claim-carried-epoch next) 20)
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
