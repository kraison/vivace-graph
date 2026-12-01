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
