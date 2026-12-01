;;;; tests/rules/sequenced-tests.lisp -- is a rule sequenced, and the
;;;; body's other readings (derived validity §8.1, §8.2, §8.6, #509).

(in-package #:graph-db/rules-test)

(in-suite rules-suite)

(defparameter *seq-not-claim-body*
  "(claim ?p rtt-claim \"app\" ?a \"deployed-on\" \"host\" ?h)
   (claim-current ?p)
   (not (claim ?q rtt-claim \"app\" ?a \"blocked\" \"host\" ?h))")

(defparameter *seq-control-body*
  "(claim ?p rtt-claim \"app\" ?a \"deployed-on\" \"host\" ?h)
   (claim-current ?p)
   (once (claim ?q rtt-claim \"app\" ?a \"deployed-on\" \"host\" ?h))")

(defparameter *seq-present-body*
  (concatenate 'string *union-body* " (claim-valid-now ?p)"))

(defparameter *seq-gain-loss-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\")
   (claim-recorded-at ?p ?r)
   (instant-offset ?r \"PT1S\" ?g)
   (instant-offset ?r \"PT2S\" ?l)
   (now ?t) (instant>= ?t ?g) (instant< ?t ?l)")

(defparameter *seq-rt-as-of-body*
  "(claim ?p rt-claim \"app\" ?a \"deployed-on\" \"host\" ?h)
   (claim-current ?p)")

(defmacro seq-at ((instant) &body body)
  "BODY with the evaluation instant bound to INSTANT."
  `(let ((graph-db::*evaluation-instant* ,instant))
     ,@body))

(defun seq-compile (g &rest args)
  "The def-rule of ARGS compiled against G."
  (graph-db.rules:compile-rule
   g (apply #'graph-db.rules::%make-rule-spec
            :source :def-rule :version "1" args)))

(defun seq-reason (compiled)
  "COMPILED's unsequenced reason."
  (graph-db.rules:compiled-rule-unsequenced-reason compiled))

(test seq-the-up-rule-is-sequenced
  "Derived validity §8.6: the up rule is sequenced, with no reason."
  (with-rules-graph (g)
    (let ((c (graph-db.rules:compile-rule g (union-rule g))))
      (is (graph-db.rules:compiled-rule-sequenced-p c))
      (is (null (seq-reason c))))))

(test seq-reasons-name-what-keeps-a-rule-out
  "Derived validity §8.6: each way out names itself, in the order
%SEQUENCED-PROBLEM checks."
  (with-rules-graph (g)
    (with-production ("seq-prod" :version "1" :family rt-claim
                                  :body *web-watch-body*
                                  :action (lambda (e m) (list e m)))
      (is (search "a production"
                  (seq-reason
                   (graph-db.rules:compile-production g "seq-prod")))))
    (is (search "the head family is not temporal"
                (seq-reason (seq-compile g :name "seq-rt"
                                         :family "rt-claim"
                                         :head *union-rt-head*
                                         :body *union-rt-body*))))
    (is (search "the extent policy is stated"
                (seq-reason (seq-compile g :name "seq-stated"
                                         :family "rtt-claim"
                                         :head *union-head*
                                         :body *union-body*
                                         :extent-policy :stated
                                         :valid-from "?a"))))
    (is (search "the rule is recursive"
                (seq-reason (seq-compile g :name "seq-recursive"
                                         :family "rtt-claim"
                                         :head *tt-head*
                                         :body *tt-step-body*))))
    (is (search "is a not over a claim"
                (seq-reason (seq-compile g :name "seq-not-claim"
                                         :family "rtt-claim"
                                         :head *union-head*
                                         :body *seq-not-claim-body*))))
    (is (search "is not a claim goal, a test or a threshold"
                (seq-reason (seq-compile g :name "seq-control"
                                         :family "rtt-claim"
                                         :head *union-head*
                                         :body *seq-control-body*))))
    (is (search "reads the present"
                (seq-reason (seq-compile g :name "seq-present"
                                         :family "rtt-claim"
                                         :head *union-head*
                                         :body *seq-present-body*))))))

(test seq-all-time-goals-drop-a-loss-comparison
  "Derived validity §8.1: over all time a loss threshold only bounds the
end; NOW/1 goes too when no gain threshold remains."
  (with-rules-graph (g)
    (let* ((c (seq-compile g :name "seq-fresh" :family "rtt-claim"
                           :head *fresh-head* :body *fresh-body*))
           (goals (graph-db.rules::compiled-rule-goals c))
           (all (graph-db.rules::%all-time-goals c)))
      (is-true (graph-db.rules:compiled-rule-sequenced-p c))
      (is (notany (lambda (goal)
                    (graph-db.rules::%engine-goal-p goal "NOW" 1))
                  all))
      (is (notany (lambda (goal)
                    (graph-db.rules::%engine-goal-p goal "INSTANT<" 2))
                  all))
      (is (equal (remove-if
                  (lambda (goal)
                    (or (graph-db.rules::%engine-goal-p goal "NOW" 1)
                        (graph-db.rules::%engine-goal-p
                         goal "INSTANT<" 2)))
                  goals)
                 all)))
    (let* ((c (seq-compile g :name "seq-both" :family "rtt-claim"
                           :head *fresh-head*
                           :body *seq-gain-loss-body*))
           (all (graph-db.rules::%all-time-goals c)))
      (is (some (lambda (goal)
                  (graph-db.rules::%engine-goal-p goal "NOW" 1))
                all))
      (is (some (lambda (goal)
                  (graph-db.rules::%engine-goal-p goal "INSTANT>=" 2))
                all))
      (is (notany (lambda (goal)
                    (graph-db.rules::%engine-goal-p goal "INSTANT<" 2))
                  all)))
    (let ((c (seq-compile g :name "seq-flat" :family "rt-claim"
                          :head *union-rt-head*
                          :body *union-rt-body*)))
      (is (eq (graph-db.rules::compiled-rule-goals c)
              (graph-db.rules::%all-time-goals c))))))

(test seq-as-of-goals-restrict-the-temporal-claim-goals
  "Derived validity §8.2: each temporal claim goal is followed at once by
a claim-valid-at on its own ?c; a non-temporal one gains nothing."
  (with-rules-graph (g)
    (let* ((instant (ts 2026 6 1))
           (c (seq-compile g :name "seq-host-version"
                           :family "rtt-claim"
                           :head *host-version-head*
                           :body *host-version-body*))
           (goals (graph-db.rules::compiled-rule-goals c))
           (as-of (graph-db.rules::%as-of-goals c instant)))
      (is (= (+ 2 (length goals)) (length as-of)))
      (dolist (tail (butlast as-of))
        (let ((goal (first tail)) (next (second tail)))
          (when (graph-db.rules::%claim-read-goal-p goal)
            (is-true (and next
                          (graph-db.rules::%engine-goal-p
                           next "CLAIM-VALID-AT" 2)
                          (eq (second next) (second goal))
                          (string= (third next)
                                   "2026-06-01T00:00:00.000000000Z")))))))
    (let* ((c (seq-compile g :name "seq-rt-as-of" :family "rtt-claim"
                           :head *union-head*
                           :body *seq-rt-as-of-body*))
           (goals (graph-db.rules::compiled-rule-goals c))
           (as-of (graph-db.rules::%as-of-goals c (ts 2026 6 1))))
      (is (equal goals as-of))
      (is (notany (lambda (goal)
                    (graph-db.rules::%engine-goal-p
                     goal "CLAIM-VALID-AT" 2))
                  as-of)))
    (let* ((c (graph-db.rules:compile-rule g (union-rule g)))
           (as-of (graph-db.rules::%as-of-goals c (ts 2026 6 1)))
           (fused (graph-db::%fuse-validity as-of)))
      (is (graph-db.rules::%engine-goal-p
           (first fused) "CLAIM-CURRENT-VALID" 10)))))
