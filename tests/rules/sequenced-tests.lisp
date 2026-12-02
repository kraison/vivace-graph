;;;; tests/rules/sequenced-tests.lisp -- is a rule sequenced, and the
;;;; body's other readings (derived validity §8.1, §8.2, §8.6, #509).

(in-package #:graph-db/rules-test)

(in-suite rules-suite)

(defparameter *seq-not-claim-body*
  "(claim ?p rtt-claim \"app\" ?a \"deployed-on\" \"host\" ?h)
   (claim-current ?p)
   (not (if (claim ?q rtt-claim \"app\" ?a \"blocked\" \"host\" ?h)
            (claim ?r rtt-claim \"app\" ?a \"frozen\" \"host\" ?h)))")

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
    (is (search "is a not over more than one claim goal"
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

;;; The present pass and the history pass (derived validity §4, §8).

(defun seq-premise (g app)
  "APP's first deployed-on claim."
  (first (claims-touching g 'rtt-claim :app app :role :subject
                          :relation "deployed-on")))

(defun seq-up (g app)
  "APP's current up claims, earliest start first."
  (remove app (union-live g) :key #'claim-subject-key
                             :test-not #'string=))

(defun seq-run (g instant &rest keys)
  "RUN-RULE of the stored up rule as of INSTANT; KEYS are RUN-RULE's."
  (seq-at (instant)
    (apply #'graph-db.rules:run-rule g "up" keys)))

(defun seq-store (g)
  "The up rule; web on h1 over [Feb 1, Apr 30]; api on h2 from Mar 1."
  (union-rule g)
  (union-deploy g "web" "h1" (ts 2026 2 1) (ts 2026 4 30))
  (union-deploy g "api" "h2" (ts 2026 3 1)))

(defun seq-quiet-p (report)
  "REPORT derived and swept nothing."
  (and (eq :derived (graph-db.rules:rule-report-outcome report))
       (zerop (graph-db.rules:rule-report-derived report))
       (zerop (graph-db.rules:rule-report-swept report))))

(test seq-a-plain-pass-derives-what-holds-now
  "§8.2: a plain pass reads the present; the ended period is not
derived."
  (with-rules-graph (g)
    (seq-store g)
    (let ((report (seq-run g (ts 2026 6 1))))
      (is (eq :derived (graph-db.rules:rule-report-outcome report)))
      (is (= 1 (graph-db.rules:rule-report-derived report)))
      (is (null (seq-up g "web")))
      (let ((api (seq-up g "api")))
        (is (= 1 (length api)))
        (when api
          (is-true (union-extent-is (claim-extent (first api))
                                    (ts 2026 3 1) nil)))))))

(test seq-a-history-pass-derives-the-past
  "§8.3: :HISTORY evaluates over all time."
  (with-rules-graph (g)
    (seq-store g)
    (let ((report (seq-run g (ts 2026 6 1) :history t)))
      (is (= 2 (graph-db.rules:rule-report-derived report)))
      (let ((web (seq-up g "web")))
        (is (= 1 (length web)))
        (when web
          (is-true (union-extent-is (claim-extent (first web))
                                    (ts 2026 2 1) (ts 2026 4 30)))))
      (is (= 1 (length (seq-up g "api")))))))

(test seq-a-plain-pass-leaves-closed-runs-alone
  "§4: a closed run is written by the tuple reconcile and never touched
by a full pass."
  (with-rules-graph (g)
    (seq-store g)
    (seq-run g (ts 2026 6 1) :history t)
    (let ((report (seq-run g (ts 2026 6 1))))
      (is-true (seq-quiet-p report))
      (is (= 1 (graph-db.rules:rule-report-kept report)))
      (is (= 1 (length (seq-up g "web")))))))

(test seq-a-premise-that-closes-closes-its-conclusion
  "§15: the conclusion ends at the instant its premise does, the same
claim, still believed."
  (with-rules-graph (g)
    (union-rule g)
    (union-deploy g "api" "h2" (ts 2026 3 1))
    (seq-run g (ts 2026 6 1))
    (let ((before (first (seq-up g "api"))))
      (is-true before)
      (with-transaction ((graph-db::transaction-manager g))
        (close-validity (seq-premise g "api") (ts 2026 7 31)))
      (let ((report (seq-run g (ts 2026 9 1)))
            (after (seq-up g "api")))
        (is-true (seq-quiet-p report))
        (is (= 1 (length after)))
        (when (and before after)
          (is (equalp (graph-db:id before) (graph-db:id (first after))))
          (is-true (union-extent-is (claim-extent (first after))
                                    (ts 2026 3 1) (ts 2026 7 31))))))))

(test seq-a-retracted-premise-retracts-its-conclusion
  "§1: retraction means support was withdrawn."
  (with-rules-graph (g)
    (union-rule g)
    (union-deploy g "api" "h2" (ts 2026 3 1))
    (seq-run g (ts 2026 6 1))
    (is (= 1 (length (seq-up g "api"))))
    (with-transaction ((graph-db::transaction-manager g))
      (retract-claim (seq-premise g "api")))
    (let ((report (seq-run g (ts 2026 9 1))))
      (is (= 1 (graph-db.rules:rule-report-swept report)))
      (is (null (seq-up g "api")))
      (is (= 1 (length (union-claims g)))))))

(test seq-derived-ended-and-derived-again-is-two-claims
  "§15: a head derived, ended and derived again holds two current
claims."
  (with-rules-graph (g)
    (union-rule g)
    (union-deploy g "web" "h1" (ts 2026 2 1) (ts 2026 2 28))
    (seq-run g (ts 2026 2 15))
    (is (= 1 (length (seq-up g "web"))))
    (union-deploy g "web" "h2" (ts 2026 4 1))
    (seq-run g (ts 2026 4 15))
    (let ((web (seq-up g "web")))
      (is (= 2 (length web)))
      (when (= 2 (length web))
        (is-true (union-extent-is (claim-extent (first web))
                                  (ts 2026 2 1) (ts 2026 2 28)))
        (is-true (union-extent-is (claim-extent (second web))
                                  (ts 2026 4 1) nil))))))

(test seq-a-past-change-waits-for-a-history-pass
  "§4.1, §15: a change confined to the past is left alone by a plain
pass and reconciled by :HISTORY."
  (with-rules-graph (g)
    (union-rule g)
    (union-deploy g "web" "h1" (ts 2026 2 1) (ts 2026 4 30))
    (seq-run g (ts 2026 9 1) :history t)
    (union-deploy g "web" "h2" (ts 2026 4 15) (ts 2026 5 31))
    (let ((report (seq-run g (ts 2026 9 1)))
          (web (seq-up g "web")))
      (is-true (seq-quiet-p report))
      (is (= 1 (length web)))
      (when web
        (is-true (union-extent-is (claim-extent (first web))
                                  (ts 2026 2 1) (ts 2026 4 30)))))
    (seq-run g (ts 2026 9 1) :history t)
    (let ((web (seq-up g "web")))
      (is (= 1 (length web)))
      (when web
        (is-true (union-extent-is (claim-extent (first web))
                                  (ts 2026 2 1) (ts 2026 5 31)))))))

(test seq-a-new-version-rebuilds-what-holds-now
  "Plan call 1: a tuple that holds now under another rule version is
re-derived; a closed run keeps the version that wrote it until a
history pass."
  (with-rules-graph (g)
    (seq-store g)
    (seq-run g (ts 2026 6 1) :history t)
    (with-transaction ((graph-db::transaction-manager g))
      (let ((c (copy (graph-db.rules::%stored-rule g "up"))))
        (setf (graph-db.rules:rule-version c) "2")
        (save c)))
    (seq-run g (ts 2026 6 1))
    (is (equal "2" (claim-rule-version (first (seq-up g "api")))))
    (is (equal "1" (claim-rule-version (first (seq-up g "web")))))
    (seq-run g (ts 2026 6 1) :history t)
    (is (equal "2" (claim-rule-version (first (seq-up g "web")))))))

(defun seq-ended-apps (g from to)
  "Apps old-FROM below old-TO, each deployed over 2025's first quarter."
  (loop for i from from below to
        do (union-deploy g (format nil "old-~4,'0D" i) "h9"
                         (ts 2025 1 1) (ts 2025 3 31))))

(test seq-the-selection-reads-the-present
  "§15: the selection takes the validity route for the body's first
claim goal and for the head's relation, and its cost stays flat as
closed history is added to both."
  (with-rules-graph (g)
    (union-rule g)
    (dolist (app '("a" "b" "c"))
      (union-deploy g app "h1" (ts 2026 1 1)))
    (seq-ended-apps g 0 20)
    (seq-run g (ts 2026 12 1) :history t)
    (let ((resolved-1 0) (resolved-2 0) (report-1 nil) (report-2 nil))
      (counting-resolutions (resolved)
        (setf report-1 (seq-run g (ts 2026 12 1))
              resolved-1 resolved))
      (seq-ended-apps g 20 220)
      (seq-run g (ts 2026 12 1) :history t)
      (is (= 223 (length (union-live g))))
      (counting-resolutions (resolved)
        (setf report-2 (seq-run g (ts 2026 12 1))
              resolved-2 resolved))
      (is-true (seq-quiet-p report-1))
      (is-true (seq-quiet-p report-2))
      (is (plusp resolved-1))
      (is (= resolved-1 resolved-2))
      (is (= (graph-db.rules:rule-report-inferences report-1)
             (graph-db.rules:rule-report-inferences report-2))))))

(test seq-a-plain-pass-inside-a-transaction
  "Review focus 1: inside the caller's transaction the validity index
answers nothing; the selection still derives the same."
  (with-rules-graph (g)
    (seq-store g)
    (with-transaction ((graph-db::transaction-manager g))
      (seq-run g (ts 2026 6 1)))
    (is (null (seq-up g "web")))
    (is (= 1 (length (seq-up g "api"))))))

(test seq-a-foreign-premise-reaches-the-reconcile
  "Review focus 2: a premise in another store of the scope is read by
the selection and by the tuple reconcile."
  (with-two-stores (a b)
    (union-rule a)
    (union-deploy b "web" "h1" (ts 2026 2 1) (ts 2026 4 30))
    (union-deploy b "api" "h2" (ts 2026 3 1))
    (let ((report (seq-run a (ts 2026 6 1) :scope (list a b))))
      (is (eq :derived (graph-db.rules:rule-report-outcome report)))
      (is (= 1 (length (seq-up a "api"))))
      (is (null (seq-up a "web"))))
    (seq-run a (ts 2026 6 1) :scope (list a b) :history t)
    (let ((web (seq-up a "web")))
      (is (= 1 (length web)))
      (when web
        (is-true (union-extent-is (claim-extent (first web))
                                  (ts 2026 2 1) (ts 2026 4 30)))))
    (is (null (claims-by-relation b 'rtt-claim "up")))))

(test seq-an-open-only-filter-loses-the-history
  "Review focus 3: an open-only filter restricts over all time too, so
the conclusion is retracted when its premise closes."
  (with-rules-graph (g)
    (let ((c (graph-db.rules:compile-rule
              g (union-rule
                 g :body (concatenate 'string *union-body*
                                      " (claim-valid-to ?p nil)")))))
      (is-true (graph-db.rules:compiled-rule-sequenced-p c)))
    (union-deploy g "api" "h2" (ts 2026 3 1))
    (seq-run g (ts 2026 6 1))
    (is (= 1 (length (seq-up g "api"))))
    (with-transaction ((graph-db::transaction-manager g))
      (close-validity (seq-premise g "api") (ts 2026 7 31)))
    (seq-run g (ts 2026 9 1))
    (is (null (seq-up g "api")))))

(defparameter *seq-recent-head*
  "(claim ?c rtt-claim \"app\" ?a \"recent\" nil nil)")

(defparameter *seq-recent-body*
  "(claim ?p rtt-claim \"app\" ?a \"deployed-on\" \"host\" ?h)
   (claim-current ?p) (claim-valid-from ?p ?start)
   (instant-offset ?start \"P30D\" ?until)
   (now ?t) (instant< ?t ?until)")

(defun seq-recent (g)
  "The current recent claims."
  (remove-if-not #'claim-current-p
                 (claims-by-relation g 'rtt-claim "recent")))

(test seq-a-stated-rule-keeps-its-ended-runs
  "§8.6, plan call 8: a :STATED rule's plain pass spares a run that
ended before the evaluation instant, with its records; :HISTORY
evaluates the body as written and sweeps it."
  (with-rules-graph (g)
    (write-rule g :name "recent" :version "1" :family "rtt-claim"
                  :extent-policy :stated
                  :valid-from "?start" :valid-to "?until"
                  :head *seq-recent-head* :body *seq-recent-body*)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (seq-at ((ts 2026 2 10)) (graph-db.rules:run-rule g "recent"))
    (let ((claim (first (seq-recent g))))
      (is-true claim)
      (when claim
        (is-true (union-extent-is (claim-extent claim)
                                  (ts 2026 2 1) (ts 2026 3 3)))))
    (let ((report (seq-at ((ts 2026 6 1))
                    (graph-db.rules:run-rule g "recent")))
          (claim (first (seq-recent g))))
      (is-true (seq-quiet-p report))
      (is-true claim)
      (when claim
        (is (= 1 (count-if #'claim-current-p
                           (derived-from-records g claim))))))
    (let ((report (seq-at ((ts 2026 6 1))
                    (graph-db.rules:run-rule g "recent" :history t))))
      (is (= 1 (graph-db.rules:rule-report-swept report)))
      (is (null (seq-recent g))))))

;;; The forward step over all time, and the timers (derived validity
;;; §8.1, §8.5).

(defparameter *seq-young-head*
  "(claim ?c rtt-claim \"app\" ?a \"young\" nil nil)")

(defparameter *seq-young-body*
  "(claim ?p rtt-claim \"app\" ?a \"deployed-on\" \"host\" ?h)
   (claim-current ?p) (claim-valid-from ?p ?s)
   (instant-offset ?s \"P30D\" ?d) (now ?t) (instant< ?t ?d)")

(test seq-forward-a-premise-already-past-its-flip
  "Review focus 4: a premise committed after its loss threshold's flip
instant still derives its closed run; the delta variant does not test
the clock."
  (with-rules-graph (g)
    (write-rule g :name "young" :version "1" :family "rtt-claim"
                  :head *seq-young-head* :body *seq-young-body*)
    (graph-db.rules:enable-forward-rules g)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (let ((young (remove-if-not
                  #'claim-current-p
                  (claims-by-relation g 'rtt-claim "young"))))
      (is (= 1 (length young)))
      ;; The envelope: a loss bound's own start is unknown, so the
      ;; run's start is a range (EXTENT-INTERSECTION).
      (when young
        (let ((extent (claim-extent (first young))))
          (is (local-time:timestamp=
               (ts 2026 2 1) (bound-earliest (extent-start extent))))
          (is (local-time:timestamp=
               (ts 2026 3 3) (bound-latest (extent-end extent)))))))
    (is-true (run-rules-is-quiet g))))

(test seq-forward-a-past-change-is-reconciled
  "§4.1, §15: a change confined to the past is a delta like any other."
  (with-rules-graph (g)
    (union-forward g)
    (union-deploy g "web" "h1" (ts 2026 2 1) (ts 2026 4 30))
    (union-deploy g "web" "h2" (ts 2026 4 15) (ts 2026 5 31))
    (let ((web (seq-up g "web")))
      (is (= 1 (length web)))
      (when web
        (is-true (union-extent-is (claim-extent (first web))
                                  (ts 2026 2 1) (ts 2026 5 31)))))
    (is-true (run-rules-is-quiet g))))

(test seq-loss-timers-are-not-scheduled
  "§8.5, plan call 4: a sequenced rule's loss needs no timer, its flip
instant being the end the run stores; another rule's still does."
  (with-rules-graph (g)
    (write-rule g :name "fresh" :version "1" :family "rtt-claim"
                  :head *fresh-head* :body *fresh-body*)
    (graph-db.rules:enable-forward-rules g)
    (commit-runs-web g "h1")
    (is (equal '("h1") (fresh-hosts g)))
    (is (eql 0 (getf (graph-db.rules:forward-rules-status g) :timers))))
  (with-rules-graph (g)
    (write-rule g :name "fresh-flat" :version "1" :family "rt-claim"
                  :head "(claim ?c rt-claim \"host\" ?h \"fresh-flat\"
                                nil nil)"
                  :body *fresh-body*)
    (graph-db.rules:enable-forward-rules g)
    (commit-runs-web g "h1")
    (is (eql 1 (getf (graph-db.rules:forward-rules-status g) :timers)))))

(defparameter *seq-settled-head*
  "(claim ?c rtt-claim \"app\" ?a \"seq-settled\" nil nil)")

(defparameter *seq-settled-body*
  "(claim ?p rtt-claim \"app\" ?a \"deployed-on\" \"host\" ?h)
   (claim-current ?p) (claim-recorded-at ?p ?r)
   (instant-offset ?r \"PT30S\" ?d) (now ?t) (instant>= ?t ?d)")

(defun seq-settled-timers (history)
  "The timers ENABLE-FORWARD-RULES leaves for a gain rule over one open
premise and one that ended in 2025, both written before the opt-in."
  (with-rules-graph (g)
    (write-rule g :name "seq-settled" :version "1" :family "rtt-claim"
                  :head *seq-settled-head* :body *seq-settled-body*)
    (union-deploy g "web" "h1" (ts 2026 1 1))
    (union-deploy g "old" "h2" (ts 2025 1 1) (ts 2025 3 31))
    (graph-db.rules:enable-forward-rules g :history history)
    (getf (graph-db.rules:forward-rules-status g) :timers)))

(test seq-a-plain-pass-schedules-from-the-present
  "Plan call 3: a plain pass schedules the timers of the matches that
hold at the evaluation instant; :HISTORY schedules every match's."
  (is (eql 1 (seq-settled-timers nil)))
  (is (eql 2 (seq-settled-timers t))))

;;; The as-of reading and the validity route (derived validity §4.2).

(defparameter *seq-apart-body*
  "(claim ?p rtt-claim \"app\" ?a \"deployed-on\" \"host\" ?h)
   (/= ?h \"none\") (claim-current ?p)")

(test seq-as-of-goals-bring-claim-current-beside-its-claim
  "§4.2: the validity route needs the claim goal's two filters right
behind it, so the as-of reading moves a later (claim-current ?c) up;
a test moved before another test changes no solution."
  (with-rules-graph (g)
    (let* ((c (graph-db.rules:compile-rule
               g (union-rule g :body *seq-apart-body*)))
           (goals (graph-db.rules::%as-of-goals c (ts 2026 6 1)))
           (names (mapcar (lambda (goal) (symbol-name (first goal)))
                          goals)))
      (is (equal '("CLAIM" "CLAIM-VALID-AT" "CLAIM-CURRENT" "/=") names))
      (is (string= "CLAIM-CURRENT-VALID"
                   (symbol-name
                    (first (first (graph-db::%fuse-validity goals)))))))
    ;; One claim variable read by two goals: the test moves once.
    (let* ((c (graph-db.rules:compile-rule
               g (graph-db.rules::%make-rule-spec
                  :source :def-rule :name "seq-twice" :version "1"
                  :family "rtt-claim" :head *union-head*
                  :body "(claim ?p rtt-claim \"app\" ?a \"deployed-on\"
                                \"host\" ?h)
                         (claim ?p rtt-claim \"app\" ?a \"deployed-on\"
                                ?ons ?o)
                         (claim-current ?p)")))
           (goals (graph-db.rules::%as-of-goals c (ts 2026 6 1))))
      (is (= 1 (count "CLAIM-CURRENT" goals
                      :key (lambda (goal) (symbol-name (first goal)))
                      :test #'string=))))
    (union-deploy g "web" "h1" (ts 2026 1 1))
    (seq-ended-apps g 0 20)
    (let ((resolved-here 0))
      (counting-resolutions (resolved)
        (seq-run g (ts 2026 12 1))
        (setf resolved-here resolved))
      (is (plusp resolved-here))
      (is (= 1 (length (union-live g)))))))

(test seq-a-stated-rule-in-a-plain-family-keeps-its-ended-claim
  "§8.6 names every :STATED rule: in a family without temporal identity
a plain pass spares the ended claim too."
  (with-rules-graph (g)
    (write-rule g :name "recent" :version "1" :family "rt-claim"
                  :extent-policy :stated
                  :valid-from "?start" :valid-to "?until"
                  :head "(claim ?c rt-claim \"app\" ?a \"recent\" nil nil)"
                  :body *seq-recent-body*)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (seq-at ((ts 2026 2 10)) (graph-db.rules:run-rule g "recent"))
    (is (= 1 (length (derived g 'rt-claim "recent"))))
    (let ((report (seq-at ((ts 2026 6 1))
                    (graph-db.rules:run-rule g "recent"))))
      (is-true (seq-quiet-p report))
      (is (= 1 (length (derived g 'rt-claim "recent")))))))
