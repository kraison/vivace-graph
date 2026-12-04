;;;; tests/rules/blocker-tests.lisp -- a NOT over a claim in a sequenced
;;;; rule (derived validity §9, #509).

(in-package #:graph-db/rules-test)

(in-suite rules-suite)

(defparameter *blk-body*
  (concatenate
   'string *union-body*
   " (not (claim ?m rtt-claim \"app\" ?a \"paused\" nil nil))"))

(defparameter *blk-current-body*
  (concatenate
   'string *union-body*
   " (not (if (claim ?m rtt-claim \"app\" ?a \"paused\" nil nil)
              (claim-current ?m)))"))

(defparameter *blk-rt-body*
  (concatenate
   'string *union-body*
   " (not (claim ?m rt-claim \"app\" ?a \"paused\" nil nil))"))

(defparameter *blk-rt-current-body*
  (concatenate
   'string *union-body*
   " (not (if (claim ?m rt-claim \"app\" ?a \"paused\" nil nil)
              (claim-current ?m)))"))

(defparameter *blk-join-body*
  (concatenate
   'string *union-body*
   " (not (if (claim ?m rtt-claim \"app\" ?a \"paused\" nil nil)
              (claim ?n rtt-claim \"app\" ?a \"frozen\" nil nil)))"))

(defun blk-pause (g app from to &key (producer "ops"))
  "PRODUCER's pause of APP over [FROM, TO], open at TO NIL.  => the
claim.  One producer's pauses of an app may not overlap."
  (with-transaction ((graph-db::transaction-manager g))
    (make-rtt-claim-unary
     :graph g :subject-namespace :app :subject-key app
     :relation "paused" :producer producer :standing :observed
     :extent (if to
                 (interval from to)
                 (temporal-extent:make-interval
                  (temporal-extent:exact-bound from)
                  (temporal-extent:unknown-bound)
                  :semantics :validity :standing :observed)))))

(defun blk-pause-timeless (g app)
  "A pause of APP with no extent, in the family without validity."
  (with-transaction ((graph-db::transaction-manager g))
    (make-rt-claim-unary
     :graph g :subject-namespace :app :subject-key app
     :relation "paused" :producer "ops" :standing :observed)))

(defun blk-retract (g claim)
  "Retract CLAIM in its own transaction."
  (with-transaction ((graph-db::transaction-manager g))
    (retract-claim claim)))

(defun blk-rule (g &rest args)
  "The up rule with *BLK-BODY*; ARGS override its keywords."
  (apply #'union-rule g (append args (list :body *blk-body*))))

(defun blk-compile (g body)
  "The up head over BODY, compiled and not stored."
  (seq-compile g :name "blk" :family "rtt-claim"
                 :head *union-head* :body body))

(defun blk-entries (compiled)
  (graph-db.rules::compiled-rule-blockers compiled))

(defun blk-rows (g compiled goals)
  "GOALS' solutions, each row ending with its blockers' lists."
  (let ((graph-db::*claim-scope* (list g)))
    (graph-db.rules::%solutions
     compiled g
     (graph-db.rules::%make-rule-report :rule-name "blk")
     goals
     (append (graph-db.rules::compiled-rule-vars compiled)
             (mapcar #'fourth (blk-entries compiled))))))

(defun blk-apps (g compiled goals)
  "The apps GOALS answers."
  (let ((graph-db::*claim-scope* (list g)))
    (mapcar #'first
            (graph-db.rules::%solutions
             compiled g
             (graph-db.rules::%make-rule-report :rule-name "blk")
             goals))))

(defun blk-row (rows app)
  (find app rows :key #'first :test #'string=))

(defun blk-before (instant)
  (local-time:timestamp- instant 1 :nsec))

(defun blk-after (instant)
  (local-time:timestamp+ instant 1 :nsec))

(defun blk-runs-are (g app &rest periods)
  "True when APP's current up claims are exactly PERIODS, each
(FROM TO) with TO NIL for an open end, in start order."
  (let ((runs (seq-up g app)))
    (and (= (length runs) (length periods))
         (every (lambda (run period)
                  (union-extent-is (claim-extent run)
                                   (first period) (second period)))
                runs periods))))

(defun blk-head-name (goal)
  (and (consp goal) (symbolp (first goal)) (symbol-name (first goal))))

;;; The readings (plan Task 3, step 1)

(test blk-a-not-over-a-claim-is-sequenced
  "Derived validity §9: a NOT over one claim goal is a blocker, and the
rule is sequenced."
  (with-rules-graph (g)
    (dolist (body (list *blk-body* *blk-current-body*))
      (let* ((c (blk-compile g body))
             (entries (blk-entries c)))
        (is-true (graph-db.rules:compiled-rule-sequenced-p c))
        (is (= 1 (length entries)))
        (when entries
          (is-true (member (first (first entries))
                           (graph-db.rules::compiled-rule-goals c)
                           :test #'eq)))))
    (let* ((c (blk-compile g *blk-current-body*))
           (inner (third (third (first (blk-entries c))))))
      (is (string= "AND" (blk-head-name inner)))
      (is (eq (second (first (blk-entries c))) (second inner)))
      (is (string= "CLAIM-CURRENT" (blk-head-name (third inner)))))))

(test blk-reasons-name-a-not-that-is-no-blocker
  "A NOT that is no blocker keeps the rule unsequenced, and says why."
  (with-rules-graph (g)
    (is (search "more than one claim goal"
                (seq-reason (blk-compile g *blk-join-body*))))))

(test blk-all-time-goals-collect-every-blocker
  "Over all time the NOT becomes a goal collecting every claim the
negated goal matches."
  (with-rules-graph (g)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (union-deploy g "api" "h2" (ts 2026 2 1))
    (blk-pause g "web" (ts 2026 3 1) (ts 2026 3 31))
    (blk-pause g "web" (ts 2026 5 1) (ts 2026 5 31))
    (let* ((c (blk-compile g *blk-body*))
           (goals (graph-db.rules::%all-time-goals c))
           (entry (first (blk-entries c))))
      (is (notany (lambda (goal) (string= "NOT" (blk-head-name goal)))
                  goals))
      (is (eql (position (first entry)
                         (graph-db.rules::compiled-rule-goals c))
               (position (third entry) goals)))
      (let ((rows (blk-rows g c goals)))
        (is (= 2 (length (third (blk-row rows "web")))))
        (is-true (blk-row rows "api"))
        (is (null (third (blk-row rows "api"))))))))

(test blk-a-tested-blocker-reads-every-claim
  "Plan call 2 (#515): with CLAIM-CURRENT inside the NOT the collector
answers each current claim, whichever the index returns first."
  (dolist (retracted '(:march :may))
    (with-rules-graph (g)
      (union-deploy g "web" "h1" (ts 2026 2 1))
      (let ((march (blk-pause g "web" (ts 2026 3 1) (ts 2026 3 31)))
            (may (blk-pause g "web" (ts 2026 5 1) (ts 2026 5 31))))
        (blk-retract g (if (eq retracted :march) march may))
        (let* ((c (blk-compile g *blk-current-body*))
               (rows (blk-rows g c (graph-db.rules::%all-time-goals c)))
               (blockers (third (blk-row rows "web")))
               (left (if (eq retracted :march) may march)))
          (is (= 1 (length blockers)))
          (when blockers
            (is (equalp (graph-db:id left)
                        (graph-db:id (first blockers))))))))))

;;; AND under a NOT (#515)

(defparameter *blk-and-body*
  (concatenate
   'string *union-body*
   " (not (and (claim ?m rtt-claim \"app\" ?a \"paused\" nil nil)
               (claim-current ?m)))"))

(defparameter *blk-and-two-body*
  (concatenate
   'string *union-body*
   " (not (and (claim ?m rtt-claim \"app\" ?a \"paused\" nil nil)
               (claim-current ?m)
               (claim-standing ?m \"observed\")))"))

(defparameter *blk-and-join-body*
  (concatenate
   'string *union-body*
   " (not (and (claim ?m rtt-claim \"app\" ?a \"paused\" nil nil)
               (claim ?n rtt-claim \"app\" ?a \"frozen\" nil nil)))"))

(defun blk-two-pauses-one-retracted (g retracted)
  "web deployed, paused in March and in May, RETRACTED (:march or
:may) retracted.  => the pause still current."
  (union-deploy g "web" "h1" (ts 2026 2 1))
  (let ((march (blk-pause g "web" (ts 2026 3 1) (ts 2026 3 31)))
        (may (blk-pause g "web" (ts 2026 5 1) (ts 2026 5 31))))
    (blk-retract g (if (eq retracted :march) march may))
    (if (eq retracted :march) may march)))

(test blk-an-and-under-not-tests-every-claim
  "#515: run as written, (not (and C (claim-current ?m))) asks every
claim C matches, whichever the index returns first."
  (dolist (retracted '(:march :may))
    (with-rules-graph (g)
      (blk-two-pauses-one-retracted g retracted)
      (let ((c (blk-compile g *blk-and-body*)))
        (is (null (blk-apps g c (graph-db.rules::compiled-rule-goals c)))
            "~A retracted: the other pause is current" retracted)))))

(test blk-an-and-under-not-is-a-blocker
  "(not (and C T ...)) is a blocker as (not (if C T)) is: the rule is
sequenced and the collector carries every test after C."
  (with-rules-graph (g)
    (dolist (body (list *blk-and-body* *blk-and-two-body*))
      (let ((c (blk-compile g body)))
        (is-true (graph-db.rules:compiled-rule-sequenced-p c))
        (is (= 1 (length (blk-entries c))))))
    (let* ((c (blk-compile g *blk-and-two-body*))
           (entry (first (blk-entries c)))
           (inner (third (third entry))))
      (is (equal '("AND" "CLAIM" "CLAIM-CURRENT" "CLAIM-STANDING")
                 (cons (blk-head-name inner)
                       (mapcar #'blk-head-name (rest inner)))))
      (is (eq (second entry) (second inner))))
    (is (search "more than one claim goal"
                (seq-reason (blk-compile g *blk-and-join-body*))))))

(test blk-an-and-blocker-reads-only-current-claims
  "The AND form in a full pass: a retracted pause cuts nothing."
  (with-rules-graph (g)
    (blk-rule g :body *blk-and-body*)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (blk-retract g (blk-pause g "web" (ts 2026 3 1) (ts 2026 3 31)))
    (blk-pause g "web" (ts 2026 5 1) (ts 2026 5 31))
    (seq-run g (ts 2026 6 1) :history t)
    (is-true (blk-runs-are
              g "web"
              (list (ts 2026 2 1) (blk-before (ts 2026 5 1)))
              (list (blk-after (ts 2026 5 31)) nil)))))

(test blk-as-of-goals-restrict-the-blocker
  "As of an instant the negated claim is restricted to it; a blocker
with no extent blocks at every instant (plan call 11)."
  (with-rules-graph (g)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (blk-pause g "web" (ts 2026 3 1) (ts 2026 3 31))
    (let ((c (blk-compile g *blk-body*)))
      (flet ((apps (instant)
               (blk-apps g c (graph-db.rules::%as-of-goals c instant))))
        (is (null (apps (ts 2026 3 15))))
        (is (equal '("web") (apps (ts 2026 4 15)))))))
  (with-rules-graph (g)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (blk-pause-timeless g "web")
    (let ((c (blk-compile g *blk-rt-body*)))
      (flet ((apps (instant)
               (blk-apps g c (graph-db.rules::%as-of-goals c instant))))
        (is (null (apps (ts 2026 3 15))))
        (is (null (apps (ts 2026 4 15))))))))

(test blk-variants-make-the-blocker-positive
  "The selecting variant: RULE-DELTA on the blocker's claim, the claim
goal, and the body with no negation left."
  (with-rules-graph (g)
    (let* ((c (blk-compile g *blk-body*))
           (entry (first (blk-entries c)))
           (variants (graph-db.rules::%blocker-variants c)))
      (is (= 1 (length variants)))
      (when variants
        (let ((goals (first variants)))
          (is (string= "RULE-DELTA" (blk-head-name (first goals))))
          (is (eq (second (second entry)) (second (first goals))))
          (is (equal "paused" (third (first goals))))
          (is (eq (second entry) (second goals)))
          (is (notany (lambda (goal)
                        (member (blk-head-name goal)
                                '("NOT" "AGGREGATE-ALL")
                                :test #'equal))
                      (cddr goals))))))
    (let ((c (seq-compile g :name "blk-rt" :family "rt-claim"
                            :head *union-rt-head*
                            :body *union-rt-body*)))
      (is (null (graph-db.rules::%blocker-variants c))))))

;;; The passes (plan Task 3, step 2)

(test blk-a-blocker-in-the-middle-makes-two-runs
  "Derived validity §9: a blocker in a conclusion's middle leaves two
runs, a nanosecond clear of it; a blocker is no premise (plan call 5)."
  (with-rules-graph (g)
    (blk-rule g)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (blk-pause g "web" (ts 2026 3 1) (ts 2026 3 31))
    (let ((report (seq-run g (ts 2026 6 1) :history t)))
      (is (= 2 (graph-db.rules:rule-report-derived report))))
    (is-true (blk-runs-are
              g "web"
              (list (ts 2026 2 1) (blk-before (ts 2026 3 1)))
              (list (blk-after (ts 2026 3 31)) nil)))
    (dolist (run (seq-up g "web"))
      (is (= 1 (length (graph-db.rules:premises-of g run)))))))

(test blk-blockers-that-overlap-cut-once
  "Review focus 1: two producers' overlapping blockers cut one gap."
  (with-rules-graph (g)
    (blk-rule g)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (blk-pause g "web" (ts 2026 3 1) (ts 2026 4 15))
    (blk-pause g "web" (ts 2026 4 1) (ts 2026 4 30) :producer "qa")
    (seq-run g (ts 2026 6 1) :history t)
    (is-true (blk-runs-are
              g "web"
              (list (ts 2026 2 1) (blk-before (ts 2026 3 1)))
              (list (blk-after (ts 2026 4 30)) nil)))))

(test blk-a-blocker-over-an-edge-shortens-the-run
  "Review focus 1: a blocker over a run's edge shortens it."
  (with-rules-graph (g)
    (blk-rule g)
    (union-deploy g "web" "h1" (ts 2026 2 1) (ts 2026 4 30))
    (blk-pause g "web" (ts 2026 1 1) (ts 2026 2 10))
    (blk-pause g "web" (ts 2026 4 20) (ts 2026 5 31))
    (seq-run g (ts 2026 6 1) :history t)
    (is-true (blk-runs-are
              g "web"
              (list (blk-after (ts 2026 2 10))
                    (blk-before (ts 2026 4 20)))))))

(test blk-a-blocker-with-no-extent-blocks-all-time
  "Derived validity §9, §15: a blocker with no extent blocks all time,
in a history pass and in a plain one."
  (with-rules-graph (g)
    (blk-rule g :body *blk-rt-body*)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (blk-pause-timeless g "web")
    (let ((report (seq-run g (ts 2026 6 1) :history t)))
      (is (= 0 (graph-db.rules:rule-report-derived report))))
    (let ((report (seq-run g (ts 2026 6 1))))
      (is (= 0 (graph-db.rules:rule-report-derived report))))
    (is (null (seq-up g "web")))))

(test blk-a-retracted-blocker-blocks-a-plain-not
  "Review focus 2 (#479): a retracted blocker still blocks unless the
body tests CLAIM-CURRENT inside the NOT."
  (with-rules-graph (g)
    (blk-rule g)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (blk-retract g (blk-pause g "web" (ts 2026 3 1) (ts 2026 3 31)))
    (seq-run g (ts 2026 6 1) :history t)
    (is-true (blk-runs-are
              g "web"
              (list (ts 2026 2 1) (blk-before (ts 2026 3 1)))
              (list (blk-after (ts 2026 3 31)) nil))))
  (with-rules-graph (g)
    (blk-rule g :body *blk-current-body*)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (blk-retract g (blk-pause g "web" (ts 2026 3 1) (ts 2026 3 31)))
    (seq-run g (ts 2026 6 1) :history t)
    (is-true (blk-runs-are g "web" (list (ts 2026 2 1) nil)))))

(test blk-a-plain-pass-reads-the-blocker-of-now
  "A plain pass's negation is ordinary: blocked now, nothing; holding
now, the tuple reconciled over all time."
  (with-rules-graph (g)
    (blk-rule g)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (blk-pause g "web" (ts 2026 5 15) (ts 2026 6 15))
    (let ((report (seq-run g (ts 2026 6 1))))
      (is (= 0 (graph-db.rules:rule-report-derived report))))
    (is (null (seq-up g "web")))
    (let ((report (seq-run g (ts 2026 7 1))))
      (is (= 2 (graph-db.rules:rule-report-derived report))))
    (is-true (blk-runs-are
              g "web"
              (list (ts 2026 2 1) (blk-before (ts 2026 5 15)))
              (list (blk-after (ts 2026 6 15)) nil)))))

(test blk-a-plain-pass-misses-a-past-blocker
  "Plan call 7: a blocker for a period already over is not seen by a
plain pass; a history pass sees it."
  (with-rules-graph (g)
    (blk-rule g)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (seq-run g (ts 2026 6 1))
    (is-true (blk-runs-are g "web" (list (ts 2026 2 1) nil)))
    (blk-pause g "web" (ts 2026 3 1) (ts 2026 3 31))
    (let ((report (seq-run g (ts 2026 6 1))))
      (is (= 0 (graph-db.rules:rule-report-derived report)))
      (is (= 0 (graph-db.rules:rule-report-swept report))))
    (is-true (blk-runs-are g "web" (list (ts 2026 2 1) nil)))
    (seq-run g (ts 2026 6 1) :history t)
    (is-true (blk-runs-are
              g "web"
              (list (ts 2026 2 1) (blk-before (ts 2026 3 1)))
              (list (blk-after (ts 2026 3 31)) nil)))))

(test blk-a-blocker-in-another-store
  "Review focus 4: a blocker in another store of the scope is read."
  (with-two-stores (a b)
    (blk-rule a)
    (union-deploy a "web" "h1" (ts 2026 2 1))
    (blk-pause b "web" (ts 2026 3 1) (ts 2026 3 31))
    (seq-run a (ts 2026 6 1) :scope (list a b) :history t)
    (is-true (blk-runs-are
              a "web"
              (list (ts 2026 2 1) (blk-before (ts 2026 3 1)))
              (list (blk-after (ts 2026 3 31)) nil)))))

(test blk-a-wholly-blocked-solution-is-not-counted
  "Plan call 9: a solution a blocker covers whole is counted nowhere."
  (with-rules-graph (g)
    (blk-rule g)
    (union-deploy g "web" "h1" (ts 2026 2 1) (ts 2026 4 30))
    (blk-pause g "web" (ts 2026 1 1) (ts 2026 12 31))
    (let ((report (seq-run g (ts 2026 6 1) :history t)))
      (is (eq :derived (graph-db.rules:rule-report-outcome report)))
      (is (= 0 (graph-db.rules:rule-report-derived report)))
      (is (= 0 (graph-db.rules:rule-report-disjoint-premises
                report))))
    (is (null (seq-up g "web")))))

;;; The forward step (plan Task 4)

(defparameter *blk-settled-head*
  "(claim ?c rtt-claim \"app\" ?a \"blk-settled\" nil nil)")

(defparameter *blk-settled-body*
  "(claim ?p rtt-claim \"app\" ?a \"deployed-on\" \"host\" ?h)
   (claim-current ?p) (claim-recorded-at ?p ?r)
   (instant-offset ?r \"PT1S\" ?g) (now ?t) (instant>= ?t ?g)
   (not (claim ?m rtt-claim \"app\" ?a \"paused\" nil nil))")

(defun blk-forward (g &rest args)
  "The blocked up rule stored, then forward mode on."
  (apply #'blk-rule g args)
  (graph-db.rules:enable-forward-rules g))

(defun blk-last-paths (g)
  "The paths of the last forward step's reports."
  (mapcar #'graph-db.rules:rule-report-path
          (graph-db.rules::forward-state-last-reports
           (graph-db.rules::%forward-state g))))

(test blk-forward-a-blocker-splits-and-its-retraction-rejoins
  "Derived validity §9, §15: a blocker in the middle makes two runs and
its retraction one again, each by a forward step and no full pass."
  (with-rules-graph (g)
    (blk-forward g :body *blk-current-body*)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (is-true (blk-runs-are g "web" (list (ts 2026 2 1) nil)))
    (let ((pause (blk-pause g "web" (ts 2026 3 1) (ts 2026 3 31))))
      (is-true (blk-runs-are
                g "web"
                (list (ts 2026 2 1) (blk-before (ts 2026 3 1)))
                (list (blk-after (ts 2026 3 31)) nil)))
      (is (equal '(:forward) (blk-last-paths g)))
      (blk-retract g pause))
    (is-true (blk-runs-are g "web" (list (ts 2026 2 1) nil)))
    (is (equal '(:forward) (blk-last-paths g)))
    (is-true (run-rules-is-quiet g))))

(test blk-forward-a-past-blocker-splits-a-closed-run
  "Derived validity §9, §15: a blocker for a period already over
splits a run that has ended, which no full pass would see."
  (with-rules-graph (g)
    (blk-forward g)
    (union-deploy g "web" "h1" (ts 2026 2 1) (ts 2026 4 30))
    (is-true (blk-runs-are g "web"
                           (list (ts 2026 2 1) (ts 2026 4 30))))
    (blk-pause g "web" (ts 2026 3 1) (ts 2026 3 31))
    (is-true (blk-runs-are
              g "web"
              (list (ts 2026 2 1) (blk-before (ts 2026 3 1)))
              (list (blk-after (ts 2026 3 31)) (ts 2026 4 30))))
    (is-true (run-rules-is-quiet g))))

(test blk-forward-a-timeless-blocker-retracts
  "Derived validity §9, §15: a blocker with no extent retracts the
conclusion; its retraction brings the run back."
  (with-rules-graph (g)
    (blk-forward g :body *blk-rt-current-body*)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (is-true (blk-runs-are g "web" (list (ts 2026 2 1) nil)))
    (let ((pause (blk-pause-timeless g "web")))
      (is (null (seq-up g "web")))
      (blk-retract g pause))
    (is-true (blk-runs-are g "web" (list (ts 2026 2 1) nil)))
    (is-true (run-rules-is-quiet g))))

(test blk-forward-an-edited-blocker-moves-the-gap
  "Review focus 5: a blocker's period edited in place moves the gap."
  (with-rules-graph (g)
    (blk-forward g)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (let ((pause (blk-pause g "web" (ts 2026 3 1) (ts 2026 3 31))))
      (with-transaction ((graph-db::transaction-manager g))
        (let ((copy (copy (graph-db:lookup-vertex (graph-db:id pause)
                                                  :graph g))))
          (setf (claim-extent copy)
                (interval (ts 2026 4 1) (ts 2026 4 30)))
          (save copy))))
    (is-true (blk-runs-are
              g "web"
              (list (ts 2026 2 1) (blk-before (ts 2026 4 1)))
              (list (blk-after (ts 2026 4 30)) nil)))
    (is-true (run-rules-is-quiet g))))

(test blk-forward-another-tuple-is-left-alone
  "A blocker selects the tuples it can block and no other."
  (with-rules-graph (g)
    (blk-forward g)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (union-deploy g "api" "h2" (ts 2026 2 1))
    (let* ((before (first (seq-up g "web")))
           (id (graph-db:id before))
           (revision (graph-db::revision before)))
      (blk-pause g "api" (ts 2026 3 1) (ts 2026 3 31))
      (let ((after (first (seq-up g "web"))))
        (is (equalp id (graph-db:id after)))
        (is (eql revision (graph-db::revision after)))))
    (is (= 2 (length (seq-up g "api"))))
    (is-true (run-rules-is-quiet g))))

(test blk-a-gain-under-a-blocker-gets-its-timer
  "Review focus 3, plan call 6: the scheduler ignores blockers, so a
gain whose tuple is blocked when its premise arrives still starts."
  (with-rules-graph (g)
    (write-rule g :name "blk-settled" :version "1" :family "rtt-claim"
                  :head *blk-settled-head* :body *blk-settled-body*)
    (graph-db.rules:enable-forward-rules g)
    (let ((now (local-time:now)))
      (blk-pause g "web"
                 (local-time:timestamp- now 1 :sec)
                 (local-time:timestamp+ now 300000000 :nsec)))
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (is (eql 1 (getf (graph-db.rules:forward-rules-status g) :timers)))
    (is (null (union-live g "blk-settled")))
    (is-true (wait-until
              (lambda () (= 1 (length (union-live g "blk-settled"))))
              3))))
