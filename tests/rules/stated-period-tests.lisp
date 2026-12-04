;;;; tests/rules/stated-period-tests.lisp -- derived validity §6 (#509).

(in-package #:graph-db/rules-test)

(in-suite rules-suite)

(defparameter *stated-head*
  "(claim ?c rtt-claim \"host\" ?h \"changed\" nil nil)")

(defparameter *stated-body*
  "(claim ?new rtt-claim \"host\" ?h \"digest\" ?ons ?d2)
   (claim-current ?new) (claim-valid-from ?new ?start)
   (claim ?old rtt-claim \"host\" ?h \"digest\" ?ons1 ?d1)
   (/= ?d1 ?d2)
   (claim-valid-to ?old ?end) (instant< ?end ?start)
   (instant-offset ?start \"PT24H\" ?until)")

(defun stated-rule (stated-g &rest stated-args)
  "WRITE-RULE of the changed rule; ARGS override its keywords."
  (apply #'write-rule stated-g
         (append stated-args
                 (list :name "changed" :version "1" :family "rtt-claim"
                       :extent-policy :stated
                       :valid-from "?start" :valid-to "?until"
                       :head *stated-head* :body *stated-body*))))

(test stated-record-reads-back
  (with-rules-graph (stated-g)
    (let* ((stated-record (stated-rule stated-g))
           (stated-spec (graph-db.rules::rule-spec-of stated-record)))
      (is (eq :stated
              (graph-db.rules:rule-extent-policy stated-record)))
      (is (equal "?start"
                 (graph-db.rules::rule-valid-from stated-record)))
      (is (equal "?until"
                 (graph-db.rules::rule-valid-to stated-record)))
      (is (eq :stated
              (graph-db.rules:rule-spec-extent-policy stated-spec)))
      (is (equal "?start"
                 (graph-db.rules::rule-spec-valid-from stated-spec)))
      (is (equal "?until"
                 (graph-db.rules::rule-spec-valid-to stated-spec))))))

(test stated-compiles-to-its-variables
  (with-rules-graph (stated-g)
    (let* ((stated-compiled
             (graph-db.rules:compile-rule
              stated-g (stated-rule stated-g)))
           (stated-from
             (graph-db.rules::compiled-rule-valid-from-var
              stated-compiled))
           (stated-to
             (graph-db.rules::compiled-rule-valid-to-var
              stated-compiled))
           (stated-vars
             (graph-db.rules::compiled-rule-vars stated-compiled)))
      (is-true stated-from)
      (is-true stated-to)
      (is (member stated-from stated-vars))
      (is (member stated-to stated-vars))
      (is (equal "?start" (graph-db.rules::%term-label stated-from)))
      (is (equal "?until" (graph-db.rules::%term-label stated-to))))))

(test stated-pairing-is-refused-at-commit
  (with-rules-graph (stated-g)
    (dolist (stated-case
             '(((:valid-from nil) "needs valid-from")
               ((:extent-policy :premises) "only under :stated")
               ((:valid-from "?nowhere") "is not a body variable")
               ((:valid-to "?start") "the same variable")))
      (signals graph-db.rules:rule-compile-error
        (handler-bind
            ((graph-db.rules:rule-compile-error
               (lambda (stated-error)
                 (is (search
                      (second stated-case)
                      (graph-db.rules:rule-compile-error-reason
                       stated-error))))))
          (apply #'stated-rule stated-g (first stated-case))))
      (is (null (graph-db:index-lookup
                 stated-g 'graph-db.rules:rule
                 '(graph-db.rules::name) "changed"))))))

(test stated-def-rule-carries-the-period
  (unwind-protect
       (progn
         (graph-db.rules::%register-def-rule
          "stated-image" :version "1" :family "rtt-claim"
          :head *stated-head* :body *stated-body*
          :extent-policy :stated :valid-from "?start")
         (let ((stated-spec
                 (graph-db.rules:find-def-rule "stated-image")))
           (is (eq :stated
                   (graph-db.rules:rule-spec-extent-policy stated-spec)))
           (is (equal "?start"
                      (graph-db.rules::rule-spec-valid-from stated-spec)))
           (is (null
                (graph-db.rules::rule-spec-valid-to stated-spec)))))
    (graph-db.rules:undef-rule "stated-image")))

(defun stated-digest (stated-g stated-host stated-digest stated-from
                      &optional stated-to)
  "Write one observed digest over [FROM, TO], with NIL an unknown end."
  (with-transaction ((graph-db::transaction-manager stated-g))
    (make-rtt-claim-binary
     :graph stated-g :subject-namespace :host :subject-key stated-host
     :relation "digest" :object-namespace :digest
     :object-key stated-digest :producer "scan" :standing :observed
     :extent (if stated-to
                 (interval stated-from stated-to)
                 (temporal-extent:make-interval
                  (temporal-extent:exact-bound stated-from)
                  (temporal-extent:unknown-bound)
                  :semantics :validity :standing :observed)))))

(defun stated-seed (stated-g)
  "h1: d1 Feb 1-28, d2 Mar 1-31, d1 from Apr 1; h2: d1 from Feb 1."
  (stated-digest stated-g "h1" "d1" (ts 2026 2 1) (ts 2026 2 28))
  (stated-digest stated-g "h1" "d2" (ts 2026 3 1) (ts 2026 3 31))
  (stated-digest stated-g "h1" "d1" (ts 2026 4 1))
  (stated-digest stated-g "h2" "d1" (ts 2026 2 1)))

(defun stated-claims (stated-g)
  "All changed claims, including any incorrectly left by a refused run."
  (claims-by-relation stated-g 'rtt-claim "changed"))

(defun stated-check-periods (stated-g &optional stated-own-ends)
  "Check both changes and their exact periods (derived validity §6)."
  (let ((stated-claims (stated-claims stated-g)))
    (is (= 2 (length stated-claims)))
    (dolist (stated-month '(3 4))
      (let ((stated-claim
              (find-if
               (lambda (stated-claim)
                 (local-time:timestamp=
                  (ts 2026 stated-month 1)
                  (temporal-extent:bound-latest
                   (temporal-extent:extent-start
                    (claim-extent stated-claim)))))
               stated-claims)))
        (is-true stated-claim)
        (when stated-claim
          (is (equal "h1" (claim-subject-key stated-claim)))
          (let ((stated-end
                  (temporal-extent:extent-end
                   (claim-extent stated-claim))))
            (if (and stated-own-ends (= stated-month 4))
                (is (temporal-extent:bound-unknown-p stated-end))
                (is (local-time:timestamp=
                     (ts 2026 stated-month (if stated-own-ends 31 2))
                     (temporal-extent:bound-latest stated-end))))))))))

(defun stated-ends-body ()
  "Read each new value's end instead of adding a day (spec §6)."
  (concatenate 'string
               (subseq *stated-body* 0
                       (search "(instant-offset" *stated-body*))
               "(claim-valid-to ?new ?until)"))

(test stated-rule-derives-one-claim-per-change
  (with-rules-graph (stated-g)
    (stated-seed stated-g)
    (let ((stated-report
            (graph-db.rules:run-rule stated-g (stated-rule stated-g))))
      (is (eq :derived (graph-db.rules:rule-report-outcome stated-report)))
      (is (= 2 (graph-db.rules:rule-report-derived stated-report)))
      (is (= 0 (graph-db.rules:rule-report-disjoint-premises
                stated-report))))
    (stated-check-periods stated-g)))

(test stated-claim-cites-its-premises
  (with-rules-graph (stated-g)
    (stated-seed stated-g)
    (graph-db.rules:run-rule stated-g (stated-rule stated-g))
    (is (= 2 (length (stated-claims stated-g))))
    (dolist (stated-claim (stated-claims stated-g))
      (let* ((stated-start
               (temporal-extent:bound-latest
                (temporal-extent:extent-start (claim-extent stated-claim))))
             (stated-month
               (if (local-time:timestamp= stated-start (ts 2026 3 1))
                   3 4))
             (stated-premises
               (graph-db.rules:premises-of stated-g stated-claim)))
        (is (= 2 (length stated-premises)))
        (dolist (stated-expected (list (1- stated-month) stated-month))
          (is (find-if
               (lambda (stated-premise)
                 (and (equal "h1" (claim-subject-key stated-premise))
                      (equal "digest" (claim-relation stated-premise))
                      (equal (if (= stated-expected 3) "d2" "d1")
                             (claim-object-key stated-premise))
                      (local-time:timestamp=
                       (ts 2026 stated-expected 1)
                       (temporal-extent:bound-latest
                        (temporal-extent:extent-start
                         (claim-extent stated-premise))))))
               stated-premises)))))))

(test stated-open-end
  (with-rules-graph (stated-g)
    (stated-digest stated-g "h3" "d1" (ts 2026 2 1) (ts 2026 2 28))
    (stated-digest stated-g "h3" "d2" (ts 2026 3 1))
    (let ((stated-report
            (graph-db.rules:run-rule
             stated-g (stated-rule stated-g :valid-to nil))))
      (is (= 1 (graph-db.rules:rule-report-derived stated-report))))
    (is (= 1 (length (stated-claims stated-g))))
    (dolist (stated-claim (stated-claims stated-g))
      (let ((stated-extent (claim-extent stated-claim)))
        (is (local-time:timestamp=
             (ts 2026 3 1)
             (temporal-extent:bound-latest
              (temporal-extent:extent-start stated-extent))))
        (is (temporal-extent:bound-unknown-p
             (temporal-extent:extent-end stated-extent)))))))

(test stated-overlapping-periods-are-one-run
  "Derived validity §7.1: several derivations of one base tuple merge
into runs, never a refusal."
  (with-rules-graph (stated-g)
    (stated-seed stated-g)
    (let ((stated-report
            (graph-db.rules:run-rule
             stated-g (stated-rule stated-g :valid-to nil))))
      (is (eq :derived (graph-db.rules:rule-report-outcome stated-report)))
      (is (= 1 (graph-db.rules:rule-report-derived stated-report))))
    (let ((stated-claims (stated-claims stated-g)))
      (is (= 1 (length stated-claims)))
      (dolist (stated-claim stated-claims)
        (is (claim-current-p stated-claim))
        (let ((stated-extent (claim-extent stated-claim)))
          (is (local-time:timestamp=
               (ts 2026 3 1)
               (temporal-extent:bound-latest
                (temporal-extent:extent-start stated-extent))))
          (is (temporal-extent:bound-unknown-p
               (temporal-extent:extent-end stated-extent))))
        (is (= 3 (length
                  (graph-db.rules:premises-of
                   stated-g stated-claim))))))))

(test stated-valid-to-nil-per-solution
  (with-rules-graph (stated-g)
    (stated-seed stated-g)
    (let ((stated-report
            (graph-db.rules:run-rule
             stated-g (stated-rule stated-g :body (stated-ends-body)))))
      (is (= 2 (graph-db.rules:rule-report-derived stated-report))))
    (stated-check-periods stated-g t)))

(test stated-ignores-thresholds
  (with-rules-graph (stated-g)
    (stated-seed stated-g)
    (let ((stated-report
            (graph-db.rules:run-rule
             stated-g
             (stated-rule
              stated-g :body
              (concatenate 'string *stated-body*
                           " (now ?t) (instant>= ?t ?start)")))))
      (is (= 2 (graph-db.rules:rule-report-derived stated-report))))
    (stated-check-periods stated-g)))

(test stated-bad-instants-are-refused
  (dolist (stated-case
           (list (list (stated-ends-body) "?until" nil
                       "valid-from is not an instant")
                 (list *stated-body* "?until" "?start"
                       "valid-to is before valid-from")
                 (list *stated-body* "?h" nil nil)))
    (with-rules-graph (stated-g)
      (stated-seed stated-g)
      (let ((stated-report
              (graph-db.rules:run-rule
               stated-g
               (stated-rule stated-g :body (first stated-case)
                            :valid-from (second stated-case)
                            :valid-to (third stated-case)))))
        (is (eq :refused
                (graph-db.rules:rule-report-outcome stated-report)))
        (when (fourth stated-case)
          (is (eq :rule (refusal-tag stated-report)))
          (is (search (fourth stated-case) (refusal-text stated-report)))))
      (is (null (stated-claims stated-g))))))

(test stated-on-a-non-temporal-family
  (with-rules-graph (stated-g)
    (stated-seed stated-g)
    (let ((stated-report
            (graph-db.rules:run-rule
             stated-g (stated-rule
                       stated-g :family "rt-claim"
                       :head
                       "(claim ?c rt-claim \"host\" ?h \"changed\" nil nil)"))))
      (is (= 1 (graph-db.rules:rule-report-derived stated-report))))
    (let ((stated-claims
            (claims-by-relation stated-g 'rt-claim "changed")))
      (is (= 1 (length stated-claims)))
      (dolist (stated-claim stated-claims)
        (is (equal "h1" (claim-subject-key stated-claim)))
        (is-true (claim-extent stated-claim))))))

(test stated-forward-step-agrees
  (with-rules-graph (stated-g)
    (stated-rule stated-g)
    (graph-db.rules:enable-forward-rules stated-g)
    (stated-seed stated-g)
    (stated-check-periods stated-g)
    (is-true (run-rules-is-quiet stated-g))
    (with-transaction ((graph-db::transaction-manager stated-g))
      (let ((stated-old
              (copy (find "h2"
                          (claims-by-relation stated-g 'rtt-claim "digest")
                          :key #'claim-subject-key :test #'equal))))
        (setf (claim-extent stated-old)
              (interval (ts 2026 2 1) (ts 2026 5 31)))
        (save stated-old))
      (stated-digest stated-g "h2" "d2" (ts 2026 6 1)))
    (let* ((stated-all (derived stated-g 'rtt-claim "changed"))
           (stated-new (find "h2" stated-all
                             :key #'claim-subject-key :test #'equal)))
      (is (= 3 (length stated-all)))
      (is-true stated-new)
      (when stated-new
        (is (local-time:timestamp=
             (ts 2026 6 1)
             (temporal-extent:bound-latest
              (temporal-extent:extent-start (claim-extent stated-new)))))
        (is (local-time:timestamp=
             (ts 2026 6 2)
             (temporal-extent:bound-latest
              (temporal-extent:extent-end (claim-extent stated-new)))))))
    (is-true (run-rules-is-quiet stated-g))))

(test stated-rule-survives-a-reopen
  (let ((graph-db::*cache-enabled* nil))
    (with-rules-graph-dir (stated-g stated-dir)
      (stated-seed stated-g)
      (is (= 2 (graph-db.rules:rule-report-derived
                (graph-db.rules:run-rule
                 stated-g (stated-rule stated-g)))))
      (close-graph stated-g)
      (setf stated-g (open-graph *graph-name* (namestring stated-dir)))
      (let* ((graph-db:*graph* stated-g)
             (stated-report (graph-db.rules:run-rule stated-g "changed")))
        (is (= 0 (graph-db.rules:rule-report-derived stated-report)))
        (is (= 2 (graph-db.rules:rule-report-kept stated-report)))
        (is (= 0 (graph-db.rules:rule-report-swept stated-report)))
        (stated-check-periods stated-g)))))

(test stated-older-rule-records-run-unchanged
  "A slot added to a stored type reads NIL on a record that predates it;
writing neither slot fabricates that state."
  (let ((graph-db::*cache-enabled* nil))
    (with-rules-graph-dir (stated-g stated-dir)
      (stated-seed stated-g)
      (write-rule stated-g :name "seen" :version "1" :family "rtt-claim"
                  :extent-policy :premises
                  :head "(claim ?c rtt-claim \"host\" ?h \"seen\" nil nil)"
                  :body
                  "(claim ?new rtt-claim \"host\" ?h \"digest\" ?ons ?d2)
                   (claim-current ?new)")
      (is (= 4 (graph-db.rules:rule-report-derived
                (graph-db.rules:run-rule stated-g "seen" :history t))))
      (close-graph stated-g)
      (setf stated-g (open-graph *graph-name* (namestring stated-dir)))
      (let* ((graph-db:*graph* stated-g)
             (stated-record
               (first (graph-db:index-lookup
                       stated-g 'graph-db.rules:rule
                       '(graph-db.rules::name) "seen")))
             (stated-report (graph-db.rules:run-rule stated-g "seen"
                                                     :history t)))
        (is (null (graph-db.rules:rule-valid-from stated-record)))
        (is (null (graph-db.rules:rule-valid-to stated-record)))
        (is (= 0 (graph-db.rules:rule-report-derived stated-report)))
        (is (= 4 (graph-db.rules:rule-report-kept stated-report)))
        (is (= 0 (graph-db.rules:rule-report-swept stated-report)))
        (is (= 4 (length (derived stated-g 'rtt-claim "seen"))))))))

(defun stated-same-bounds-p (stated-a stated-b)
  "True when two extents start and end at the same instants.  Not
EQUAL on their sexps: a timestamp is EQUAL only to itself."
  (flet ((same (x y)
           (if (temporal-extent:bound-unknown-p x)
               (temporal-extent:bound-unknown-p y)
               (and (not (temporal-extent:bound-unknown-p y))
                    (local-time:timestamp=
                     (temporal-extent:bound-latest x)
                     (temporal-extent:bound-latest y))))))
    (and (same (temporal-extent:extent-start stated-a)
               (temporal-extent:extent-start stated-b))
         (same (temporal-extent:extent-end stated-a)
               (temporal-extent:extent-end stated-b)))))

(test stated-policy-switch-keeps-by-start
  (with-rules-graph (stated-g)
    (stated-seed stated-g)
    (let ((stated-record
            (write-rule
             stated-g :name "seen" :version "1" :family "rtt-claim"
             :extent-policy :premises
             :head "(claim ?c rtt-claim \"host\" ?h \"seen\" nil nil)"
             :body
             "(claim ?new rtt-claim \"host\" ?h \"digest\" ?ons ?d2)
              (claim-current ?new) (claim-valid-from ?new ?start)
              (instant-offset ?start \"PT24H\" ?until)")))
      (is (= 4 (graph-db.rules:rule-report-derived
                (graph-db.rules:run-rule stated-g stated-record))))
      (is (= 4 (length (derived stated-g 'rtt-claim "seen")))))
    (dolist (stated-claim (derived stated-g 'rtt-claim "seen"))
      (let ((stated-premises
              (graph-db.rules:premises-of stated-g stated-claim)))
        (is (= 1 (length stated-premises)))
        (is-true (stated-same-bounds-p
                  (claim-extent stated-claim)
                  (claim-extent (first stated-premises))))))
    (with-transaction ((graph-db::transaction-manager stated-g))
      (let ((stated-copy
              (copy (first (graph-db:index-lookup
                            stated-g 'graph-db.rules:rule
                            '(graph-db.rules::name) "seen")))))
        (setf (graph-db.rules:rule-extent-policy stated-copy) :stated
              (graph-db.rules:rule-valid-from stated-copy) "?start"
              (graph-db.rules:rule-valid-to stated-copy) "?until"
              (graph-db.rules:rule-version stated-copy) "2")
        (save stated-copy)))
    (let ((stated-report (graph-db.rules:run-rule stated-g "seen")))
      (is (= 0 (graph-db.rules:rule-report-derived stated-report)))
      (is (= 4 (graph-db.rules:rule-report-kept stated-report)))
      (is (= 0 (graph-db.rules:rule-report-swept stated-report))))
    (is (= 4 (length (derived stated-g 'rtt-claim "seen"))))
    (dolist (stated-claim (derived stated-g 'rtt-claim "seen"))
      (is (equal "2" (claim-rule-version stated-claim)))
      (let ((stated-extent (claim-extent stated-claim)))
        (is (local-time:timestamp=
             (local-time:timestamp+
              (temporal-extent:bound-latest
               (temporal-extent:extent-start stated-extent)) 24 :hour)
             (temporal-extent:bound-latest
              (temporal-extent:extent-end stated-extent))))))))
