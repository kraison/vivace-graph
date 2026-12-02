;;;; rules/sequenced.lisp -- is a rule sequenced, the body's other
;;;; readings (all time, as of an instant), and a NOT over a claim as a
;;;; blocker (derived validity §8.1, §8.2, §8.6, §9, #509).
;;;;
;;;; Last in the system: it reads %FUNCTOR-CLASS and %GOAL-LABEL from
;;;; rules/standing.lisp.

(in-package #:graph-db.rules)

(defparameter +sequenced-goal-classes+
  '(:premise :filter :reader :producer :mutable-reader :test :clock)
  "A top-level goal's class that keeps a rule sequenced (§8.6).")

(defparameter +sequenced-negated-classes+
  '(:filter :reader :mutable-reader :test)
  "A NOT's inner goal's class that keeps a rule sequenced (§8.6).")

(defun compiled-rule-sequenced-p (compiled)
  "True when COMPILED is a sequenced rule as the compiler found it
(derived validity §8.6): its UNSEQUENCED-REASON is NIL."
  (null (compiled-rule-unsequenced-reason compiled)))

(defun %literal-family-term-p (x)
  "X is a family literal: a symbol, not a variable."
  (and (symbolp x) (not (%variable-p x))))

(defun %temporal-claim-goal-p (goal)
  "GOAL is a top-level claim read over a temporal family (§8.2)."
  (and (%claim-read-goal-p goal)
       (%literal-family-term-p (third goal))
       (handler-case
           (graph-db.spacetime:claim-family-temporal-p
            (graph-db.spacetime:claim-family (third goal)))
         (graph-db.spacetime:unknown-claim-family () nil))))

;;; Blockers: a NOT over one claim goal (derived validity §9)

(defun %if2-goal-p (goal)
  "(if A B): read under a NOT as the conjunction (and A B).  The trap:
run as written, IF commits to A's first solution (#515), so a blocker
is never evaluated as IF."
  (and (consp goal) (symbolp (first goal))
       (string= (symbol-name (first goal)) "IF")
       (= 3 (length goal))))

(defun %conjunction-goals (goal)
  "The goals of (and G ...) or (if A B), in order.  NIL for any other
goal."
  (and (or (%and-goal-p goal) (%if2-goal-p goal))
       (rest goal)))

(defun %blocker-tests (goals)
  "GOALS as the tests a blocker may carry: each a goal of a class in
+SEQUENCED-NEGATED-CLASSES+, or an AND or IF of such at any depth,
flattened in order.  => (VALUES TESTS OK-P)."
  (let ((tests '()))
    (dolist (goal goals (values (nreverse tests) t))
      (let ((inner (%conjunction-goals goal)))
        (cond (inner
               (multiple-value-bind (more ok) (%blocker-tests inner)
                 (unless ok (return (values '() nil)))
                 (setf tests (revappend more tests))))
              ((member (%functor-class goal)
                       +sequenced-negated-classes+)
               (push goal tests))
              (t (return (values '() nil))))))))

(defun %blocker-parts (goal)
  "(VALUES CLAIM-GOAL TESTS) when GOAL is a blocker: (not C),
(not (and C T ...)) or (not (if C T)), C a claim read that names its
claim and each T a test of it (%BLOCKER-TESTS).  NIL otherwise."
  (when (%not-goal-p goal)
    (let* ((inner (second goal))
           (parts (%conjunction-goals inner)))
      (flet ((named (claim)
               (graph-db::%named-variable-p (second claim))))
        (cond ((%claim-read-goal-p inner)
               (and (named inner) (values inner '())))
              ((and parts
                    (%claim-read-goal-p (first parts))
                    (named (first parts)))
               (multiple-value-bind (tests ok)
                   (%blocker-tests (rest parts))
                 (and ok (values (first parts) tests)))))))))

(defun %blockers (goals)
  "COMPILED-RULE-BLOCKERS for the body GOALS: per top-level blocker,
(NOT-GOAL CLAIM-GOAL COLLECTOR VAR).  COLLECTOR binds the fresh VAR to
every claim the negated goal matches -- AND, never the text's IF."
  (loop for goal in goals
        for (claim tests) = (multiple-value-list (%blocker-parts goal))
        when claim
          collect (let ((var (make-symbol "?%BLOCKERS")))
                    (list goal claim
                          (list 'graph-db::aggregate-all
                                (list 'graph-db::bag (second claim))
                                (if tests
                                    (list* 'and claim tests)
                                    claim)
                                var)
                          var))))

(defun %goals-without-blockers (compiled goals)
  "GOALS less every blocker's NOT-GOAL and COLLECTOR, by EQ."
  (let ((blockers (compiled-rule-blockers compiled)))
    (remove-if (lambda (goal)
                 (some (lambda (entry)
                         (or (eq goal (first entry))
                             (eq goal (third entry))))
                       blockers))
               goals)))

(defun %mentions-claim-read-p (form)
  "A claim read anywhere in FORM."
  (and (consp form)
       (or (%claim-read-goal-p form)
           (some #'%mentions-claim-read-p form))))

(defun %sequenced-goal-problem (goal)
  "Why the top-level GOAL keeps a rule out of §8.6's sequenced set, or
NIL for a claim goal, a test, a threshold or a blocker (§9) -- its
reason names the goal."
  (let ((label (%goal-label goal))
        (class (%functor-class goal)))
    (cond
      ((%claim-read-goal-p goal)
       (unless (and (graph-db::%named-variable-p (second goal))
                    (%literal-family-term-p (third goal)))
         (format nil "~A does not name its claim or its family" label)))
      ((%engine-goal-p goal "CLAIM-VALID-NOW" 1)
       (format nil "~A reads the present" label))
      ((%blocker-parts goal) nil)
      ((and (%not-goal-p goal) (%mentions-claim-read-p (second goal)))
       (format nil "~A is a not over more than one claim goal and ~
its tests" label))
      ((if (eq class :not)
           (not (member (%functor-class (second goal))
                        +sequenced-negated-classes+))
           (not (member class +sequenced-goal-classes+)))
       (format nil "~A is not a claim goal, a test or a threshold"
               label)))))

(defun %sequenced-problem (compiled)
  "The first reason COMPILED is not a sequenced rule, or NIL when it is
(derived validity §8.6), in the order: a production, the head family's
temporality, the extent policy, recursion, then the body's goals."
  (let ((spec (compiled-rule-spec compiled)))
    (cond
      ((production-spec-p spec) "a production")
      ((not (graph-db.spacetime:claim-family-temporal-p
             (compiled-rule-family compiled)))
       "the head family is not temporal")
      ((eq :stated (rule-spec-extent-policy spec))
       "the extent policy is stated")
      ((eq :none (rule-spec-extent-policy spec))
       "the extent policy is none")
      ((%compiled-recursive-p compiled) "the rule is recursive")
      (t (dolist (goal (compiled-rule-goals compiled))
           (let ((problem (%sequenced-goal-problem goal)))
             (when problem (return problem))))))))

(defun %sequenced-rule-p (compiled)
  "True when COMPILED is sequenced and its stratum is not recursive at
run time (§8.6, *MERGING-SUSPENDED*)."
  (and (compiled-rule-sequenced-p compiled)
       (not *merging-suspended*)))

(defun %all-time-goals (compiled)
  "COMPILED's body read over all time (§8.1, §9): a sequenced rule's
goals less each :LOSS threshold's comparison goal, less NOW/1 when no
:GAIN threshold remains, and with each blocker's NOT replaced in place
by its collector; any other rule's goals, EQ."
  (if (not (%sequenced-rule-p compiled))
      (compiled-rule-goals compiled)
      (let* ((thresholds (compiled-rule-thresholds compiled))
             (blockers (compiled-rule-blockers compiled))
             (losses (loop for th in thresholds
                           when (eq (second th) :loss)
                             collect (first th)))
             (gain-p (some (lambda (th) (eq (second th) :gain))
                           thresholds)))
        (mapcar (lambda (goal)
                  (let ((entry (assoc goal blockers :test #'eq)))
                    (if entry (third entry) goal)))
                (remove-if (lambda (goal)
                             (or (member goal losses :test #'eq)
                                 (and (not gain-p)
                                      (%engine-goal-p goal "NOW" 1))))
                           (compiled-rule-goals compiled))))))

(defun %blocker-variants (compiled)
  "One goal list per blocker of a sequenced rule (§9): RULE-DELTA/2 on
the blocker's claim, its claim goal, then the body over all time with
no blocker left.  Its solutions' heads are the tuples a changed
blocker can block.  NIL for any other rule."
  (when (%sequenced-rule-p compiled)
    (let ((body (%goals-without-blockers compiled
                                         (%all-time-goals compiled))))
      (loop for (nil claim) in (compiled-rule-blockers compiled)
            collect (list* (list 'graph-db::rule-delta
                                 (second claim) (sixth claim))
                           claim body)))))

(defun %blocker-as-of (entry at)
  "ENTRY's NOT restricted to the instant string AT (§9): no claim the
negated goal matches is valid at AT.  A blocker with no extent blocks
at every instant, hence the second arm."
  (destructuring-bind (not-goal claim collector var) entry
    (declare (ignore not-goal var))
    (let* ((?b (second claim))
           (inner (third collector))
           (tests (if (eq inner claim) '() (cddr inner)))
           (cover (list 'or
                        (list 'graph-db::claim-valid-at ?b at)
                        (list 'not
                              (list 'graph-db::claim-valid-from
                                    ?b (make-symbol "?%ANY"))))))
      (list 'not (list* 'and claim cover tests)))))

(defun %as-of-goals (compiled instant
                     &optional (goals (compiled-rule-goals compiled)))
  "GOALS read as of INSTANT (§8.2): each top-level claim read over a
temporal family is followed at once by (claim-valid-at ?c \"INSTANT\"),
on that goal's own claim variable, and then by the body's own
(claim-current ?c) when a later top-level goal says it -- moved up, so
the three fuse to the validity route (§4.2).  A test moved ahead of
other goals changes no solution.  Nothing else moves.  A blocker's NOT
is restricted to INSTANT too (%BLOCKER-AS-OF, §9)."
  (let ((at (graph-db::%instant-string instant))
        (blockers (compiled-rule-blockers compiled))
        (moved '())
        (out '()))
    (dolist (goal goals (nreverse out))
      (cond ((member goal moved :test #'eq))
            ((assoc goal blockers :test #'eq)
             (push (%blocker-as-of (assoc goal blockers :test #'eq) at)
                   out))
            (t
             (push goal out)
             (when (%temporal-claim-goal-p goal)
               (let* ((?c (second goal))
                      (current
                        (find-if
                         (lambda (g)
                           (and (%engine-goal-p g "CLAIM-CURRENT" 1)
                                (eq (second g) ?c)
                                (not (member g moved :test #'eq))))
                         (rest (member goal goals :test #'eq)))))
                 (push (list 'graph-db::claim-valid-at ?c at) out)
                 (when current
                   (push current out)
                   (push current moved)))))))))
