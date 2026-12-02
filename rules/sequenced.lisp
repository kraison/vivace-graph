;;;; rules/sequenced.lisp -- is a rule sequenced, and the body's other
;;;; readings: all time, and as of an instant (derived validity §8.1,
;;;; §8.2, §8.6, #509).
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

(defun %not-over-claim-p (goal)
  "GOAL is a NOT over a claim read."
  (and (%not-goal-p goal)
       (%claim-read-goal-p (second goal))))

(defun %sequenced-goal-problem (goal)
  "Why the top-level GOAL keeps a rule out of §8.6's sequenced set, or
NIL for a claim goal, a test or a threshold -- its reason names the
goal."
  (let ((label (%goal-label goal)))
    (cond
      ((%claim-read-goal-p goal)
       (unless (and (graph-db::%named-variable-p (second goal))
                    (%literal-family-term-p (third goal)))
         (format nil "~A does not name its claim or its family" label)))
      ((%engine-goal-p goal "CLAIM-VALID-NOW" 1)
       (format nil "~A reads the present" label))
      ((%not-over-claim-p goal)
       (format nil "~A is a not over a claim" label))
      ((let ((class (%functor-class goal)))
         (if (eq class :not)
             (not (member (%functor-class (second goal))
                          +sequenced-negated-classes+))
             (not (member class +sequenced-goal-classes+))))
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
  "COMPILED's body read over all time (§8.1): a sequenced rule's goals
less each :LOSS threshold's comparison goal, and less NOW/1 when no
:GAIN threshold remains; any other rule's goals, EQ."
  (if (not (%sequenced-rule-p compiled))
      (compiled-rule-goals compiled)
      (let* ((thresholds (compiled-rule-thresholds compiled))
             (losses (loop for th in thresholds
                           when (eq (second th) :loss)
                             collect (first th)))
             (gain-p (some (lambda (th) (eq (second th) :gain))
                           thresholds)))
        (remove-if (lambda (goal)
                     (or (member goal losses :test #'eq)
                         (and (not gain-p)
                              (%engine-goal-p goal "NOW" 1))))
                   (compiled-rule-goals compiled)))))

(defun %as-of-goals (compiled instant
                     &optional (goals (compiled-rule-goals compiled)))
  "GOALS read as of INSTANT (§8.2): each top-level claim read over a
temporal family is followed at once by (claim-valid-at ?c \"INSTANT\"),
on that goal's own claim variable, and then by the body's own
(claim-current ?c) when a later top-level goal says it -- moved up, so
the three fuse to the validity route (§4.2).  A test moved ahead of
other goals changes no solution.  Nothing else moves."
  (let ((at (graph-db::%instant-string instant))
        (moved '())
        (out '()))
    (dolist (goal goals (nreverse out))
      (cond ((member goal moved :test #'eq))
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
