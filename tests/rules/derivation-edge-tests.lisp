;;;; tests/rules/derivation-edge-tests.lisp -- derivations as edges
;;;; (GH #636, spec §6).

(in-package #:graph-db/rules-test)

(in-suite rules-suite)

(defparameter *dm-head*
  "(claim ?c rt-claim \"host\" ?s \"dm-q\" \"host\" ?o)")

(defparameter *dm-body*
  "(claim ?p rt-claim \"host\" ?s \"dm-p\" \"host\" ?o)")

(defun dm-add-claim (g relation s-key o-key &key (producer "dm-seed"))
  (graph-db:with-transaction ((graph-db::transaction-manager g))
    (make-rt-claim-binary :graph g
                          :subject-namespace :host :subject-key s-key
                          :relation relation
                          :object-namespace :host :object-key o-key
                          :producer producer :standing :asserted)))

(test dm-derivation-is-an-edge
  "A rule run's derivation of a same-store premise is a DERIVED-FROM edge
from the derived claim to the premise."
  (with-link-rules-graph (g)
    (rl-seed g)
    (let ((rule (write-known-by g)))
      (graph-db.rules:run-rule g rule)
      (let ((derived (rpe-derived g "rule/known-by" 'rtl-claim))
            (edges (graph-db.spacetime:claims-by-producer
                    g 'graph-db.rules:derivation "rule/known-by")))
        (is (= 2 (length derived)))
        (is (= 2 (length edges)))
        (dolist (e edges)
          (is (typep e 'graph-db:edge))
          (is (string= "derived-from"
                       (graph-db.spacetime:claim-relation e)))
          (is (member (graph-db:from e) derived
                      :key #'graph-db:id :test #'equalp))
          (is (typep (graph-db.spacetime:claim-endpoint e :object)
                     'rtl-claim)))))))

(test dm-premises-and-dependents-by-edge
  "PREMISES-OF and DEPENDENTS-OF follow DERIVED-FROM edges, a retracted
record's included.  The body tracks its premise's currency, so a
retracted premise loses the derivation (docs/rules.md)."
  (with-rules-graph (g)
    (let* ((p1 (dm-add-claim g "dm-p" "a" "b"))
           (rule (write-rule
                  g :name "dm-r1" :version "1" :family "rt-claim"
                  :head *dm-head*
                  :body (concatenate
                         'string
                         *dm-body*
                         " (claim-current ?p)"))))
      (graph-db.rules:run-rule g rule)
      (let ((d (car (graph-db.spacetime:claims-by-producer
                     g 'rt-claim "rule/dm-r1"))))
        (is (rpe-set= (list p1) (graph-db.rules:premises-of g d)))
        (is (rpe-set= (list d) (graph-db.rules:dependents-of g p1)))
        (is (rpe-set= (list d)
                      (graph-db.rules:dependents-of g p1 :current t)))
        (graph-db:with-transaction ((graph-db::transaction-manager g))
          (graph-db.spacetime:retract-claim p1))
        (graph-db.rules:run-rule g rule)
        (is (not (graph-db.spacetime:claim-current-p
                  (graph-db.spacetime:claim-by-identity-key
                   g (graph-db.spacetime:claim-identity-key d)))))
        (is (rpe-set= (list p1) (graph-db.rules:premises-of g d)))
        ;; The retracted record still names its dependent.
        (is (= 1 (length (graph-db.rules:dependents-of g p1))))
        (is (null (graph-db.rules:dependents-of g p1 :current t)))))))

(test dm-regenerated-premise-gets-a-fresh-edge
  "A premise deleted with the derivation edges that cite it, in one
transaction, and written again on the same key: the next run's
derivation is one current edge, ending at the new node (GH #636)."
  (with-rules-graph (g)
    (let* ((p1 (dm-add-claim g "dm-p" "a" "b"))
           (rule (write-rule
                  g :name "dm-r2" :version "1" :family "rt-claim"
                  :head *dm-head*
                  :body *dm-body*)))
      (graph-db.rules:run-rule g rule)
      (graph-db:with-transaction ((graph-db::transaction-manager g))
        (dolist (e (graph-db.spacetime:claims-by-producer
                    g 'graph-db.rules:derivation "rule/dm-r2"))
          (graph-db:mark-deleted e))
        (graph-db:mark-deleted p1))
      (let ((p2 (dm-add-claim g "dm-p" "a" "b")))
        (is (not (equalp (graph-db:id p1) (graph-db:id p2))))
        (graph-db.rules:run-rule g rule)
        (let ((edges (remove-if-not
                      #'graph-db.spacetime:claim-current-p
                      (graph-db.spacetime:claims-by-producer
                       g 'graph-db.rules:derivation "rule/dm-r2"))))
          (is (= 1 (length edges)))
          (is (equalp (graph-db:id p2) (graph-db:to (car edges)))))))))

(test dm-premise-elsewhere-is-a-value-record
  "A premise in another store stays a binary vertex claim with object
namespace :CLAIM-ELSEWHERE and METHOD naming that store."
  (with-rules-graph-dir (g1 dir1)
    (declare (ignore dir1))
    (let ((dir2 (graph-db-test-scratch:make-scratch-directory "dm-other")))
      (unwind-protect
           (let ((g2 (graph-db:make-graph :dm-other dir2)))
             (unwind-protect
                  (progn
                    (def-claim-classes rt-claim :dm-other)
                    (graph-db.rules:def-rules-schema :dm-other)
                    (let* ((p1 (dm-add-claim g1 "dm-p" "a" "b"))
                           (rule (write-rule g2 :name "dm-cross" :version "1"
                                             :family "rt-claim"
                                             :head *dm-head*
                                             :body *dm-body*)))
                      (graph-db.rules:run-rule g2 rule :scope (list g1 g2))
                      (let ((d (car (graph-db.spacetime:claims-by-producer
                                     g2 'rt-claim "rule/dm-cross")))
                            (recs (graph-db.spacetime:claims-by-producer
                                   g2 'graph-db.rules:derivation
                                   "rule/dm-cross")))
                        (is (= 1 (length recs)))
                        (is (not (typep (car recs) 'graph-db:edge)))
                        (is (eq :claim-elsewhere
                                (graph-db.spacetime:claim-object-namespace
                                 (car recs))))
                        (is (null (graph-db.rules:premises-of
                                   g2 d :scope (list g2))))
                        (is (rpe-set= (list p1)
                                      (graph-db.rules:premises-of
                                       g2 d :scope (list g1 g2)))))))
               (graph-db:close-graph g2)))
        (uiop:delete-directory-tree dir2 :validate t
                                         :if-does-not-exist :ignore)))))

(test dm-cited-premise-not-deletable
  "DELETE-CLAIMS-BY-PRODUCER on a cited premise signals
ENDPOINT-HAS-LINK-CLAIMS; RETIRE-RULE works."
  (with-rules-graph (g)
    (dm-add-claim g "dm-p" "a" "b" :producer "dm-del")
    (let ((rule (write-rule
                 g :name "dm-r3" :version "1" :family "rt-claim"
                 :head "(claim ?c rt-claim \"dm\" ?s \"dm-q\" \"dm\" ?o)"
                 :body *dm-body*)))
      (graph-db.rules:run-rule g rule)
      (signals graph-db.spacetime:endpoint-has-link-claims
        (graph-db.spacetime:delete-claims-by-producer g 'rt-claim "dm-del"))
      (finishes (graph-db.rules:retire-rule g "dm-r3")))))

(test dm-firing-derivations-are-edges
  "A production's firing stays a vertex claim; its derivations are edges."
  (with-rules-graph (g)
    (setf (gethash "dm-noop" graph-db.rules:*production-actions*)
          (lambda (&rest args) (declare (ignore args)) nil))
    (unwind-protect
         (progn
           (graph-db:with-transaction ((graph-db::transaction-manager g))
             (graph-db.rules:make-production
              :graph g :name "dm-prod" :version "1" :family "rt-claim"
              :body *dm-body*
              :writes '("dm-q")
              :action "dm-noop"))
           (graph-db.rules:enable-forward-rules g)
           (dm-add-claim g "dm-p" "a" "b")
           (let ((firings (graph-db.spacetime:claims-by-producer
                           g 'graph-db.rules:firing "production/dm-prod"))
                 (derivs (graph-db.spacetime:claims-by-producer
                          g 'graph-db.rules:derivation "production/dm-prod")))
             (is (= 1 (length firings)))
             (is (not (typep (car firings) 'graph-db:edge)))
             (is (= 1 (length derivs)))
             (is (typep (car derivs) 'graph-db:edge))))
      (remhash "dm-noop" graph-db.rules:*production-actions*))))

(test dm-migration-refused-under-forward-rules
  "MIGRATE-STORE signals when forward rules are enabled on the graph."
  (with-rules-graph (g)
    (graph-db.rules:enable-forward-rules g)
    (unwind-protect
         (signals error (graph-db:migrate-store g))
      (graph-db.rules:disable-forward-rules g))))
