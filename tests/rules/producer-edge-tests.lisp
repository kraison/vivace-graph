;;;; tests/rules/producer-edge-tests.lisp -- producer-of edges from
;;;; derived claims and firings to rules and productions (GH #646, §5).

(in-package #:graph-db/rules-test)

(in-suite rules-suite)

(defparameter *rpe-tagged-head*
  "(claim ?c rtl-claim \"rl-things\" ?s \"rl-known-by\" \"tag\" ?o)")

(defparameter *rpe-tagged-body*
  "(claim ?p rtl-claim \"rl-things\" ?s \"rl-tag\" \"tag\" ?o)")

(defun rpe-write-tagged (g name)
  "Write the vertex-claim rule from LINK-TESTS."
  (write-rule g :name name :version "1" :family "rtl-claim"
                :head *rpe-tagged-head* :body *rpe-tagged-body*))

(defun rpe-check-report (report derived)
  (is (null (graph-db.rules:rule-report-refusals report)))
  (is (= derived (graph-db.rules:rule-report-derived report))))

(defun rpe-derived (g producer &optional (family 'rtl-claim))
  "All claims in G's FAMILY with PRODUCER."
  (graph-db.spacetime:claims-by-producer g family producer))

(defun rpe-set= (a b)
  "True when A and B hold the same nodes by ID."
  (and (= (length a) (length b))
       (null (set-exclusive-or (mapcar #'graph-db:id a)
                               (mapcar #'graph-db:id b)
                               :test #'equalp))))

(defun rpe-linked-to-p (claim record)
  (let ((producer (graph-db.spacetime:claim-endpoint claim :producer)))
    (and producer (equalp (graph-db:id producer) (graph-db:id record)))))

(test a-derived-claim-has-its-rule-edge
  "RUN-RULE on a stored rule links each derived claim to the RULE."
  (with-link-rules-graph (g)
    (rl-seed g)
    (let ((rule (rpe-write-tagged g "rpe-tagged")))
      (rpe-check-report (graph-db.rules:run-rule g rule) 1)
      (let ((claims (rpe-derived g "rule/rpe-tagged")))
        (is (= 1 (length claims)))
        (dolist (c claims)
          (is (typep c 'rtl-claim-binary))
          (is (rpe-linked-to-p c rule)))
        (is (rpe-set= claims
                      (graph-db.spacetime:node-claims
                       rule :role :producer)))))))

(test a-derived-link-claim-has-its-rule-edge
  "Same, when the rule's head is a link relation."
  (with-link-rules-graph (g)
    (rl-seed g)
    (let ((rule (write-known-by g)))
      (rpe-check-report (graph-db.rules:run-rule g rule) 2)
      (let ((claims (rpe-derived g "rule/known-by")))
        (is (= 2 (length claims)))
        (dolist (c claims)
          (is (typep c 'rl-known-by))
          (is (rpe-linked-to-p c rule)))
        (is (rpe-set= claims
                      (graph-db.spacetime:node-claims
                       rule :role :producer)))))))

(test derivation-records-have-no-producer-edge
  "The DERIVATION family opts out of producer edges."
  (with-link-rules-graph (g)
    (rl-seed g)
    (let ((rule (rpe-write-tagged g "rpe-deriv")))
      (rpe-check-report (graph-db.rules:run-rule g rule) 1)
      (let ((derivs (rpe-derived g "rule/rpe-deriv"
                                 'graph-db.rules::derivation)))
        (is (= 1 (length derivs)))
        (dolist (d derivs)
          (is (null (graph-db.spacetime:claim-endpoint d :producer))))
        (is (rpe-set= (rpe-derived g "rule/rpe-deriv")
                      (graph-db.spacetime:node-claims
                       rule :role :producer)))))))

(test an-image-only-rule-writes-no-edge
  "A DEF-RULE never stored in the graph writes no producer edge."
  (with-link-rules-graph (g)
    (rl-seed g)
    (unwind-protect
         (progn
           (graph-db.rules:def-rule "rpe-image-only"
             :version "1" :family rtl-claim
             :head *rpe-tagged-head* :body *rpe-tagged-body*)
           (rpe-check-report (graph-db.rules:run-rule g "rpe-image-only") 1)
           (let ((claims (rpe-derived g "rule/rpe-image-only")))
             (is (= 1 (length claims)))
             (dolist (c claims)
               (is (null (graph-db.spacetime:claim-endpoint
                          c :producer))))))
      (graph-db.rules:undef-rule "rpe-image-only"))))

(test a-new-version-keeps-the-edges
  "COPY, SETF RULE-VERSION, SAVE keeps the same RULE node and edges."
  (with-link-rules-graph (g)
    (rl-seed g)
    (let ((rule (write-known-by g)))
      (rpe-check-report (graph-db.rules:run-rule g rule) 2)
      (with-transaction ((graph-db::transaction-manager g))
        (let ((updated (copy rule)))
          (setf (graph-db.rules:rule-version updated) "2")
          (save updated)))
      (with-transaction ((graph-db::transaction-manager g))
        (rl-claim g "c" "rl-knows" "a"))
      (rpe-check-report (graph-db.rules:run-rule g "known-by") 1)
      (let ((claims (rpe-derived g "rule/known-by"))
            (again (graph-db.rules:find-rule g "known-by")))
        (is (= 3 (length claims)))
        (is (equalp (graph-db:id rule) (graph-db:id again)))
        (is (rpe-set= claims
                      (graph-db.spacetime:node-claims
                       again :role :producer)))))))

(test a-retired-rule-keeps-its-edges
  "Retiring a RULE disables and keeps it, so its claims' edges stay."
  (with-link-rules-graph (g)
    (rl-seed g)
    (let ((rule (rpe-write-tagged g "rpe-ret")))
      (rpe-check-report (graph-db.rules:run-rule g rule) 1)
      (graph-db.rules:retire-rule g "rpe-ret")
      (let ((claims (rpe-derived g "rule/rpe-ret")))
        (is (= 1 (length claims)))
        (dolist (c claims)
          (is (rpe-linked-to-p c rule)))
        (is (rpe-set= claims
                      (graph-db.spacetime:node-claims
                       rule :role :producer)))))))

(defun rpe-store-production (g name)
  "Store a production NAME in G, returning the PRODUCTION record."
  (setf (gethash name graph-db.rules:*production-actions*)
        (lambda (event match) (declare (ignore event match))))
  (with-transaction ((graph-db::transaction-manager g))
    (graph-db.rules:make-production
     :graph g :name name :version "1" :family "rt-claim"
     :body *web-watch-body* :salience 0 :writes '() :action name)))

(test a-firing-has-its-production-edge
  "A production's firing claim has a producer edge to the PRODUCTION."
  (with-rules-graph (g)
    (let ((prod (rpe-store-production g "rpe-prod")))
      (graph-db.rules:enable-forward-rules g)
      (commit-runs-web g "h1")
      (let ((fs (firings g "rpe-prod")))
        (is (= 1 (length fs)))
        (dolist (f fs)
          (is (rpe-linked-to-p f prod)))
        (is (rpe-set= fs
                      (graph-db.spacetime:node-claims
                       prod :role :producer)))))))

(test a-retired-productions-firings-lose-their-edge
  "Retiring a production deletes its record; its firings' edges vanish."
  (with-rules-graph (g)
    (rpe-store-production g "rpe-prod-ret")
    (graph-db.rules:enable-forward-rules g)
    (commit-runs-web g "h1")
    (graph-db.rules:retire-rule g "rpe-prod-ret")
    (let ((fs (graph-db.spacetime:claims-by-producer
               g 'graph-db.rules::firing "production/rpe-prod-ret")))
      (is (= 1 (length fs)))
      (dolist (f fs)
        (is (null (graph-db.spacetime:claim-endpoint f :producer)))))))

(test prolog-reaches-a-claims-rule
  "OUTGOING-EDGES from a derived claim over PRODUCER-OF reaches RULE."
  (with-link-rules-graph (g)
    (rl-seed g)
    (let ((rule (rpe-write-tagged g "rpe-prolog")))
      (rpe-check-report (graph-db.rules:run-rule g rule) 1)
      (let ((hits (graph-db:select-flat
                   (?r)
                   (claim ?c rtl-claim "rl-things" "a" "rl-known-by"
                          "tag" "x")
                   (graph-db:outgoing-edges
                    ?c graph-db.spacetime:producer-of ?e ?r))))
        (is (equalp (list (graph-db:id rule))
                    (mapcar #'graph-db:id hits)))))))
