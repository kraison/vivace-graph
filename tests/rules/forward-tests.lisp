;;;; tests/rules/forward-tests.lisp -- forward evaluation of rules:
;;;; the post-commit seam, deltas, the step, thresholds, productions
;;;; (docs/superpowers/specs/2026-11-04-forward-rules-design.md, #456).

(in-package #:graph-db/rules-test)

(in-suite rules-suite)

;;; The core seam: *after-commit-hooks* (spec §6, plan Task 3)

(defvar *seen* '()
  "What a test hook recorded, newest first.")

(defun seed-one (g)
  "One rt-claim in its own transaction.  Returns nothing."
  (with-transaction ((graph-db::transaction-manager g))
    (make-rt-claim-unary :graph g :subject-namespace :host
                         :subject-key "h9" :relation "reachable"
                         :producer "scan-z" :standing :observed)))

(test after-commit-hooks-run-once-outside-the-transaction
  "A hook sees the committed transaction, after the commit, with
*TRANSACTION* no longer bound: it may open a transaction of its own."
  (with-rules-graph (g)
    (let* ((*seen* '())
           (graph-db::*after-commit-hooks*
             (list (lambda (tx)
                     (push (list graph-db::*transaction*
                                 (graph-db::state tx)
                                 (length (graph-db::writes tx)))
                           *seen*)))))
      (seed-one g)
      (is (= 1 (length *seen*)))
      (when *seen*
        (is (null (first (first *seen*))))
        (is (eq :committed (second (first *seen*))))
        (is (= 1 (third (first *seen*))))))))

(test after-commit-hooks-do-not-run-on-abort
  (with-rules-graph (g)
    (let* ((*seen* '())
           (graph-db::*after-commit-hooks*
             (list (lambda (tx) (push tx *seen*)))))
      (signals simple-error
        (with-transaction ((graph-db::transaction-manager g))
          (make-rt-claim-unary :graph g :subject-namespace :host
                               :subject-key "h9" :relation "reachable"
                               :producer "scan-z" :standing :observed)
          (error "abandon the body")))
      (is (null *seen*)))))

(defun lock-free-within-p (lock seconds)
  "True when a helper thread can take LOCK within SECONDS: the caller
does not hold it (nor does anyone else)."
  (let ((got nil))
    (bt:make-thread (lambda ()
                      (bt:with-lock-held (lock) (setf got t)))
                    :name "lock probe")
    (loop repeat (ceiling (* seconds 100))
          until got
          do (sleep 0.01))
    got))

(test after-commit-hooks-run-after-the-retry-exhausted-path
  "With no retries left the whole call runs under the manager lock; the
hook still runs after that lock is released (spec §6)."
  (with-rules-graph (g)
    (let* ((*seen* '())
           (tm (graph-db::transaction-manager g))
           (graph-db::*maximum-transaction-attempts* 0)
           (graph-db::*after-commit-hooks*
             (list (lambda (tx)
                     (declare (ignore tx))
                     (push (lock-free-within-p (graph-db::tried-lock-mutex
                                                (graph-db::lock tm))
                                               2)
                           *seen*)))))
      (seed-one g)
      (is (equal '(t) *seen*)))))

;;; Deltas and the positive path (spec §3, §4.1, plan Task 4)

(defun committed-tx (thunk)
  "The TX a commit THUNK makes, captured through *AFTER-COMMIT-HOOKS*."
  (let* ((seen nil)
         (graph-db::*after-commit-hooks*
           (cons (lambda (tx) (setf seen tx))
                 graph-db::*after-commit-hooks*)))
    (funcall thunk)
    seen))

(test a-delta-nets-a-claim-created-and-deleted-in-one-transaction
  (with-rules-graph (g)
    (let ((tx (committed-tx
               (lambda ()
                 (with-transaction ((graph-db::transaction-manager g))
                   (mark-deleted
                    (make-rt-claim-unary :graph g :subject-namespace :host
                                         :subject-key "h9"
                                         :relation "reachable"
                                         :producer "scan-z"
                                         :standing :observed)))))))
      (is (zerop (hash-table-count
                  (graph-db.rules:claim-delta (graph-db::writes tx) g)))))
    ;; Control: a plain create is one +1 under its relation.
    (let* ((tx (committed-tx (lambda () (seed-one g))))
           (delta (graph-db.rules:claim-delta (graph-db::writes tx) g)))
      (is (= 1 (hash-table-count delta)))
      (is (equal '(1) (mapcar #'cdr (gethash "reachable" delta)))))))

(test a-forward-rule-derives-after-the-commit-of-its-last-premise
  (with-rules-graph (g)
    (write-web-hosts g)
    (graph-db.rules:enable-forward-rules g)
    (seed g)
    (is (= 2 (length (derived g 'rt-claim "web-hosts"))))
    ;; Nothing left for run-rules to do.
    (is (every (lambda (r) (zerop (graph-db.rules:rule-report-derived r)))
               (graph-db.rules:run-rules g)))))

(defparameter *hosts-web-fwd-head*
  "(claim ?c rt-claim \"host\" ?h \"hosts-web\" nil nil)")
(defparameter *hosts-web-fwd-body*
  "(claim ?a rt-claim \"app\" \"web\" \"hosted-on\" \"host\" ?h)")

(test a-forward-rule-derives-through-two-strata-in-one-step
  "HOSTS-WEB reads WEB-HOSTS' head; one commit of the base premises
derives both, the second rule written after the opt-in so the compiled
cache is refreshed by its commit."
  (with-rules-graph (g)
    (write-web-hosts g)
    (graph-db.rules:enable-forward-rules g)
    (write-rule g :name "hosts-web" :version "1" :family "rt-claim"
                  :head *hosts-web-fwd-head* :body *hosts-web-fwd-body*)
    (seed g)
    (is (= 2 (length (derived g 'rt-claim "web-hosts"))))
    (is (equal '("h1" "h2")
               (sort (mapcar #'claim-subject-key
                             (derived g 'rt-claim "hosts-web"))
                     #'string<)))))

(test an-opted-out-graph-derives-nothing-at-commit
  (with-rules-graph (g)
    (write-web-hosts g)
    (is-false (graph-db.rules:forward-rules-enabled-p g))
    (seed g)
    (is (null (derived g 'rt-claim "web-hosts")))
    (is (= 2 (graph-db.rules:rule-report-derived
              (graph-db.rules:run-rule g "web-hosts"))))))

;;; Lost derivations (spec §4.2, plan Task 5)

(defun runs-web-premise (g host)
  "HOST's \"runs web\" rt-claim."
  (find "web" (claims-touching g 'rt-claim :host host :role :subject
                               :relation "runs")
        :key #'claim-object-key :test #'string=))

(defun reopen-claim-in (g claim)
  "CLAIM asserted again: its transaction period re-opened as of now, in
its own transaction on G.  Returns nothing.  Not named REOPEN-CLAIM:
that is the exported function since GH #396, and this package uses
GRAPH-DB.SPACETIME, so a DEFUN of that name here would redefine it."
  (with-transaction ((graph-db::transaction-manager g))
    (let ((c (copy (graph-db:lookup-vertex (graph-db:id claim)))))
      (setf (claim-transaction-extent-sexp c)
            (extent->sexp
             (graph-db.spacetime::%open-transaction-extent
              (graph-db.spacetime::%st-now))))
      (save c))))

(defun derived-object (g name key &key (current t))
  "Rule NAME's derived rt-claim whose object key is KEY."
  (find key (derived g 'rt-claim name :current current)
        :key #'claim-object-key :test #'string=))

(defun derived-subject (g name key &key (current t))
  "Rule NAME's derived rt-claim whose subject key is KEY."
  (find key (derived g 'rt-claim name :current current)
        :key #'claim-subject-key :test #'string=))

(defun run-rules-is-quiet (g)
  "RUN-RULES derives and sweeps nothing: the forward step left the
store at the fixpoint."
  (every (lambda (r) (and (zerop (graph-db.rules:rule-report-derived r))
                          (zerop (graph-db.rules:rule-report-swept r))))
         (graph-db.rules:run-rules g)))

(test a-forward-rule-loses-its-derivation-when-a-current-premise-is-retracted
  (with-rules-graph (g)
    (write-web-hosts-current g)
    (graph-db.rules:enable-forward-rules g)
    (seed g)
    (retract-claim (runs-web-premise g "h2"))
    (is (equal '("h1") (mapcar #'claim-object-key
                               (derived g 'rt-claim "web-hosts"))))
    (let ((h2 (derived-object g "web-hosts" "h2" :current nil)))
      (is (not (null h2)))
      (when h2
        (is-false (claim-current-p h2))
        (is (= 1 (length (graph-db.rules:premises-of g h2))))))
    (is-true (run-rules-is-quiet g))))

(test a-restored-premise-re-opens-the-lost-derivation
  (with-rules-graph (g)
    (write-web-hosts-current g)
    (graph-db.rules:enable-forward-rules g)
    (seed g)
    (let ((premise (runs-web-premise g "h2"))
          (before (graph-db:id (derived-object g "web-hosts" "h2"))))
      (retract-claim premise)
      (is (null (derived-object g "web-hosts" "h2")))
      (reopen-claim-in g premise)
      (let ((after (derived-object g "web-hosts" "h2")))
        (is (not (null after)))
        (when after
          (is (equalp before (graph-db:id after)))))
      (is (= 2 (length (derived g 'rt-claim "web-hosts" :current nil))))
      (is-true (run-rules-is-quiet g)))))

(defparameter *hosts-web-current-body*
  "(claim ?a rt-claim \"app\" \"web\" \"hosted-on\" \"host\" ?h)
   (claim-current ?a)")

(test a-derivation-lost-in-one-stratum-is-lost-in-the-next
  (with-rules-graph (g)
    (write-web-hosts-current g)
    (write-rule g :name "hosts-web" :version "1" :family "rt-claim"
                  :head *hosts-web-fwd-head* :body *hosts-web-current-body*)
    (graph-db.rules:enable-forward-rules g)
    (seed g)
    (is (= 2 (length (derived g 'rt-claim "hosts-web"))))
    (retract-claim (runs-web-premise g "h2"))
    (is (equal '("h1") (mapcar #'claim-subject-key
                               (derived g 'rt-claim "hosts-web"))))
    (is-false (claim-current-p
               (derived-subject g "hosts-web" "h2" :current nil)))
    (is-true (run-rules-is-quiet g))))

(defparameter *unreached-head*
  "(claim ?c rt-claim \"host\" ?h \"unreached\" nil nil)")
(defparameter *unreached-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\")
   (not (claim ?r rt-claim \"host\" ?h \"reachable\" nil nil))")

(defun unreached-hosts (g)
  (sort (mapcar #'claim-subject-key (derived g 'rt-claim "unreached"))
        #'string<))

(test a-not-rule-follows-its-blocker-retracted-then-restored
  (with-rules-graph (g)
    (write-rule g :name "unreached" :version "1" :family "rt-claim"
                  :head *unreached-head* :body *unreached-body*)
    (graph-db.rules:enable-forward-rules g)
    (seed g)                             ; h2 is reachable, h1 is not
    (is (equal '("h1") (unreached-hosts g)))
    (with-transaction ((graph-db::transaction-manager g))
      (mark-deleted (first (claims-touching g 'rt-claim :host "h2"
                                            :role :subject
                                            :relation "reachable"))))
    (is (equal '("h1" "h2") (unreached-hosts g)))
    (with-transaction ((graph-db::transaction-manager g))
      (make-rt-claim-unary :graph g :subject-namespace :host
                           :subject-key "h1" :relation "reachable"
                           :producer "scan-b" :standing :inferred))
    (is (equal '("h2") (unreached-hosts g)))
    (is-true (run-rules-is-quiet g))))

(defun reach-pairs (g)
  (sort (mapcar (lambda (c) (concatenate 'string (claim-subject-key c)
                                         (claim-object-key c)))
                (append (derived g 'rt-claim "tc-base")
                        (derived g 'rt-claim "tc-step")))
        #'string<))

(test a-recursive-stratum-reaches-run-rules-fixpoint-after-a-retraction
  (with-rules-graph (g)
    (write-closure g)
    (graph-db.rules:enable-forward-rules g)
    (link g "a" "b")
    (link g "b" "c")
    (link g "c" "d")
    (is (equal '("ab" "ac" "ad" "bc" "bd" "cd") (reach-pairs g)))
    (retract-claim (first (claims-touching g 'rt-claim :node "b"
                                           :role :subject
                                           :relation "next")))
    (is (equal '("ab" "cd") (reach-pairs g)))
    (is-true (run-rules-is-quiet g))))

(test a-hand-retracted-derived-claim-is-re-opened
  "Review Focus 2: the derivation is still supported, so the step the
retraction's own commit triggers re-opens it; RUN-RULES agrees."
  (with-rules-graph (g)
    (write-web-hosts g)
    (graph-db.rules:enable-forward-rules g)
    (seed g)
    (let* ((h1 (derived-object g "web-hosts" "h1"))
           (before (graph-db:id h1)))
      (retract-claim h1)
      (let ((again (derived-object g "web-hosts" "h1")))
        (is (not (null again)))
        (when again
          (is (equalp before (graph-db:id again)))))
      (is (= 2 (length (derived g 'rt-claim "web-hosts" :current nil))))
      (is (null (getf (graph-db.rules:forward-rules-status g) :failures)))
      (is-true (run-rules-is-quiet g)))))

(defparameter *flagged-head*
  "(claim ?c rt-claim \"host\" ?h \"flagged\" nil nil)")
(defparameter *flagged-body*
  "(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
   (claim ?m rt-claim \"sys\" \"s\" \"mode\" \"val\" \"strict\")
   (claim-current ?m)")

(test a-premise-with-many-dependents-takes-the-targeted-path
  "Review Focus 5: one retracted premise cited by 300 derivations is
handled through provenance, each dependent re-derived with its head
bound, not by a full re-run of the rule."
  (with-rules-graph (g)
    (write-rule g :name "flagged" :version "1" :family "rt-claim"
                  :head *flagged-head* :body *flagged-body*)
    (graph-db.rules:enable-forward-rules g)
    (seed-keys g 300 :relation "up")
    (with-transaction ((graph-db::transaction-manager g))
      (make-rt-claim-binary :graph g :subject-namespace :sys
                            :subject-key "s" :relation "mode"
                            :object-namespace :val :object-key "strict"
                            :producer "ops" :standing :asserted))
    (is (= 300 (length (derived g 'rt-claim "flagged"))))
    (retract-claim (first (claims-touching g 'rt-claim :sys "s"
                                           :role :subject
                                           :relation "mode")))
    (is (null (derived g 'rt-claim "flagged")))
    (is (= 300 (length (derived g 'rt-claim "flagged" :current nil))))
    (let ((reports (graph-db.rules::forward-state-last-reports
                    (graph-db.rules::%forward-state g))))
      (is (= 1 (length reports)))
      (when reports
        (is (eq :targeted (graph-db.rules:rule-report-path
                           (first reports))))
        (is (= 300 (graph-db.rules:rule-report-swept (first reports))))))
    (is-true (run-rules-is-quiet g))))

;;; Queue, nesting, failure, status (D5, spec §6, plan Task 6)

(defvar *slow-seconds* 0
  "How long SLOW-TRUE/1 sleeps per solution; set, not bound, since the
step may run in another thread.")

(graph-db::def-global-prolog-functor slow-true/1 (?x cont)
  "Test-only: true, after *SLOW-SECONDS*."
  (declare (ignore ?x))
  (when (plusp *slow-seconds*) (sleep *slow-seconds*))
  (funcall cont))

(graph-db::def-global-prolog-functor refuse-loudly/1 (?x cont)
  "Test-only: a refusal from inside a body."
  (declare (ignore ?x cont))
  (error 'graph-db.rules::rule-run-refusal :tag :rule
         :text "refuse-loudly said no"))

(defun commit-runs-web (g host)
  "HOST runs web, in its own transaction.  Returns nothing."
  (with-transaction ((graph-db::transaction-manager g))
    (make-rt-claim-binary :graph g :subject-namespace :host
                          :subject-key host :relation "runs"
                          :object-namespace :app :object-key "web"
                          :producer "scan-t" :standing :observed)))

(defparameter *slow-web-hosts-body*
  (concatenate 'string *web-hosts-body* " (slow-true ?p)"))

(test two-committing-threads-both-get-their-derivations-and-neither-blocks
  "D5: a commit that arrives while another thread's step runs queues
its delta and returns; the running step drains it."
  (with-rules-graph (g)
    (write-rule g :name "web-hosts" :version "1" :family "rt-claim"
                  :head *web-hosts-head* :body *slow-web-hosts-body*)
    (graph-db.rules:enable-forward-rules g)
    (setf *slow-seconds* 1.0)
    (unwind-protect
         (let ((a (bt:make-thread
                   (lambda ()
                     (let ((graph-db:*graph* g))
                       (commit-runs-web g "h1")))
                   :name "committer a"))
               (depth nil)
               (elapsed nil))
           (is-true (wait-until
                     (lambda ()
                       (getf (graph-db.rules:forward-rules-status g)
                             :running-p))
                     3))
           (let ((start (get-internal-real-time)))
             (commit-runs-web g "h2")
             (setf elapsed (/ (- (get-internal-real-time) start)
                              internal-time-units-per-second)))
           (setf depth (getf (graph-db.rules:forward-rules-status g)
                             :queue-depth))
           (bt:join-thread a)
           (is (< elapsed 0.5) "the second commit waited ~,2F s" elapsed)
           (is (eql 1 depth))
           (is (equal '("h1" "h2")
                      (sort (mapcar #'claim-object-key
                                    (derived g 'rt-claim "web-hosts"))
                            #'string<))))
      (setf *slow-seconds* 0))))

(test a-nested-commit-defers-its-step-to-the-outermost
  (with-rules-graph (g)
    (write-web-hosts g)
    (graph-db.rules:enable-forward-rules g)
    (let ((inside nil))
      (with-transaction ((graph-db::transaction-manager g))
        (commit-runs-web g "h2")        ; nested: its own transaction
        (setf inside (length (derived g 'rt-claim "web-hosts")))
        (make-rt-claim-binary :graph g :subject-namespace :host
                              :subject-key "h1" :relation "runs"
                              :object-namespace :app :object-key "web"
                              :producer "scan-t" :standing :observed))
      (is (= 0 inside))
      (is (equal '("h1" "h2")
                 (sort (mapcar #'claim-object-key
                               (derived g 'rt-claim "web-hosts"))
                       #'string<))))))

(defparameter *refusing-web-hosts-body*
  (concatenate 'string *web-hosts-body* " (refuse-loudly ?p)"))

(test a-failing-rule-body-leaves-the-commit-durable-and-is-reported
  (with-rules-graph (g)
    (write-rule g :name "web-hosts" :version "1" :family "rt-claim"
                  :head *web-hosts-head* :body *refusing-web-hosts-body*)
    (graph-db.rules:enable-forward-rules g)
    (finishes (seed g))
    (is (= 2 (length (claims-touching g 'rt-claim :app "web"
                                      :role :object :relation "runs"))))
    (is (null (derived g 'rt-claim "web-hosts")))
    (let* ((status (graph-db.rules:forward-rules-status g))
           (failure (find "web-hosts" (getf status :failures)
                          :key #'car :test #'equal)))
      (is-true (getf status :enabled))
      (is (not (null failure)))
      (when failure
        (is (search "refuse-loudly" (cdr failure)))))
    (let ((r (find "web-hosts" (graph-db.rules:run-rules g)
                   :key #'graph-db.rules:rule-report-rule-name
                   :test #'string=)))
      (is (eq :refused (graph-db.rules:rule-report-outcome r))))))

;;; now/1, instant-offset/3, thresholds and timers (D3, spec §5.2,
;;; plan Task 7)

(defun wait-until (thunk seconds)
  "Poll THUNK every tenth of a second for up to SECONDS; its first
true value, or NIL."
  (loop repeat (ceiling (* seconds 10))
        do (let ((v (funcall thunk)))
             (when v (return v))
             (sleep 0.1))))

(defparameter *settled-head*
  "(claim ?c rtt-claim \"host\" ?h \"settled\" nil nil)")
(defparameter *settled-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\")
   (claim-recorded-at ?p ?r) (instant-offset ?r \"PT1S\" ?d)
   (now ?t) (instant>= ?t ?d)")

(defun settled-hosts (g)
  (mapcar #'claim-subject-key (derived g 'rtt-claim "settled")))

(test a-gain-threshold-derives-at-its-flip-instant-with-validity-from-it
  (with-rules-graph (g)
    (write-rule g :name "settled" :version "1" :family "rtt-claim"
                  :head *settled-head* :body *settled-body*)
    (graph-db.rules:enable-forward-rules g)
    (commit-runs-web g "h1")
    (is (null (settled-hosts g)))
    (is (eql 1 (getf (graph-db.rules:forward-rules-status g) :timers)))
    (is (equal '("h1") (wait-until (lambda () (settled-hosts g)) 3)))
    (let* ((premise (runs-web-premise g "h1"))
           (flip (local-time:timestamp+ (claim-recorded-at premise) 1 :sec))
           (c (first (derived g 'rtt-claim "settled"))))
      (is (local-time:timestamp= flip
                                 (bound-earliest
                                  (extent-start (claim-extent c))))))
    (is (eql 0 (getf (graph-db.rules:forward-rules-status g) :timers)))
    (is-true (run-rules-is-quiet g))))

(defparameter *fresh-head*
  "(claim ?c rtt-claim \"host\" ?h \"fresh\" nil nil)")
(defparameter *fresh-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\")
   (claim-recorded-at ?p ?r) (instant-offset ?r \"PT1S\" ?d)
   (now ?t) (instant< ?t ?d)")

(defun fresh-hosts (g)
  (mapcar #'claim-subject-key (derived g 'rtt-claim "fresh")))

(test a-loss-threshold-ends-its-claim-and-keeps-it-current
  "Derived validity §8.1: past its flip instant the claim is still
believed, its end the flip instant, and it no longer holds."
  (with-rules-graph (g)
    (write-rule g :name "fresh" :version "1" :family "rtt-claim"
                  :head *fresh-head* :body *fresh-body*)
    (graph-db.rules:enable-forward-rules g)
    (commit-runs-web g "h1")
    (is (equal '("h1") (fresh-hosts g)))
    (let* ((premise (runs-web-premise g "h1"))
           (flip (local-time:timestamp+ (claim-recorded-at premise) 1 :sec))
           (c (first (derived g 'rtt-claim "fresh"))))
      (is (local-time:timestamp= flip
                                 (bound-latest (extent-end (claim-extent c)))))
      (is-true (wait-until
                (lambda () (local-time:timestamp> (local-time:now) flip))
                3))
      ;; Long enough for a timer at the flip instant to have run.
      (sleep 0.5)
      (let ((again (first (derived g 'rtt-claim "fresh"))))
        (is-true again)
        (when again
          (is (equalp (graph-db:id c) (graph-db:id again)))
          (is (local-time:timestamp=
               flip (bound-latest (extent-end (claim-extent again)))))))
      (is (= 1 (length (select-flat (?c)
                         (claim ?c rtt-claim "host" "h1" "fresh" ?ons ?o)
                         (claim-current ?c)))))
      (is (null (select-flat (?c)
                  (claim ?c rtt-claim "host" "h1" "fresh" ?ons ?o)
                  (claim-valid-now ?c)))))
    (is-true (run-rules-is-quiet g))))

(defparameter *settled-slow-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\")
   (claim-recorded-at ?p ?r) (instant-offset ?r \"PT3S\" ?d)
   (now ?t) (instant>= ?t ?d)"
  "*SETTLED-BODY* with a three-second flip: a close and reopen on a
loaded ECL image crossed one second, the timer thread popped the timer
before the status read, and :TIMERS was 0 (#494).")

(test a-reopened-store-still-fires-a-pending-threshold
  (with-rules-graph-dir (g dir)
    (write-rule g :name "settled" :version "1" :family "rtt-claim"
                  :head *settled-head* :body *settled-slow-body*)
    (graph-db.rules:enable-forward-rules g)
    (commit-runs-web g "h1")
    (close-graph g)
    (is-false (graph-db.rules:forward-rules-enabled-p g))
    (let ((g2 (open-graph *graph-name* (namestring dir))))
      (unwind-protect
           (progn
             (graph-db.rules:enable-forward-rules g2)
             (is (eql 1 (getf (graph-db.rules:forward-rules-status g2)
                              :timers)))
             (is (equal '("h1")
                        (wait-until (lambda () (settled-hosts g2)) 5))))
        (close-graph g2)))))

(test closing-the-graph-stops-its-timers-and-drops-its-queue
  "Review Focus 3: CLOSE-GRAPH implies DISABLE-FORWARD-RULES; nothing
touches the closed store afterwards."
  (with-rules-graph (g)
    (write-rule g :name "settled" :version "1" :family "rtt-claim"
                  :head *settled-head* :body *settled-body*)
    (graph-db.rules:enable-forward-rules g)
    (commit-runs-web g "h1")
    (is (eql 1 (getf (graph-db.rules:forward-rules-status g) :timers)))
    (let ((delta (make-hash-table :test 'equal)))
      (setf (gethash "runs" delta) (list (cons :claim 1)))
      (graph-db.rules::%enqueue-delta (graph-db.rules::%forward-state g)
                                      delta))
    (close-graph g)
    (is (equal '(:enabled nil) (graph-db.rules:forward-rules-status g)))
    (is-true (wait-until
              (lambda ()
                (notany (lambda (th)
                          (string= "forward timer" (bt:thread-name th)))
                        (bt:all-threads)))
              3))
    (sleep 1.2)                         ; past the flip: no touch
    (is (equal '(:enabled nil) (graph-db.rules:forward-rules-status g)))))

(test instant-offset-refuses-months
  (is (equal '("2026-01-08T00:00:00.000000000Z")
             (select-flat (?y)
               (instant-offset "2026-01-01T00:00:00Z" "P1W" ?y))))
  (is (equal '("2026-01-02T01:01:01.000000000Z")
             (select-flat (?y)
               (instant-offset "2026-01-01T00:00:00Z" "P1DT1H1M1S" ?y))))
  (signals graph-db:query-precondition-error
    (select-flat (?y) (instant-offset "2026-01-01T00:00:00Z" "P1M" ?y)))
  (signals graph-db:query-precondition-error
    (select-flat (?y) (instant-offset "2026-01-01T00:00:00Z" "P1Y" ?y))))

(test now-is-withheld-from-free-text
  (with-rules-graph (g)
    (signals graph-db.query:prolog-guard-error
      (graph-db.query:guard-query-text "(now ?t)" g))))

;;; Productions (spec §7, plan Task 8)

(defvar *fired* '()
  "What the test actions saw, newest first: (name event key).")

(defun note-firing (name)
  "An action that records its calls on *FIRED*."
  (lambda (event match)
    (push (list name event (getf match :key)) *fired*)))

(defun fired ()
  (reverse *fired*))

(defparameter *web-watch-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\")
   (claim-current ?p)")

(defmacro with-production ((name &rest keys) &body body)
  "DEF-PRODUCTION NAME around BODY, forgotten afterwards."
  `(unwind-protect
        (progn (graph-db.rules:def-production ,name ,@keys) ,@body)
     (graph-db.rules:undef-production ,name)))

(defun firings (g name)
  "The current FIRING claims of production NAME."
  (remove-if-not #'claim-current-p
                 (claims-by-producer g 'graph-db.rules:firing
                                     (format nil "production/~A" name))))

;;; A run at exactly a flip instant (GH #535)

(defun at-flip-body (comparison)
  "A body comparing now with a premise's recording plus an hour by
COMPARISON, a string."
  (format nil "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\")
   (claim-recorded-at ?p ?r) (instant-offset ?r \"PT1H\" ?d)
   (now ?t) (~A ?t ?d)" comparison))

(defun at-flip-run (comparison)
  "A first run exactly at the flip instant of a production over
AT-FLIP-BODY: => (matched-p timers).  A production, because a
sequenced rule sets no loss timer."
  (with-rules-graph (g)
    (with-production ("at-flip" :version "1" :family rt-claim
                                :body (at-flip-body comparison)
                                :action (note-firing "at-flip"))
      (commit-runs-web g "h1")
      (let ((graph-db::*evaluation-instant*
              (local-time:timestamp+
               (claim-recorded-at (runs-web-premise g "h1")) 1 :hour)))
        (graph-db.rules:enable-forward-rules g))
      (list (and (firings g "at-flip") t)
            (getf (graph-db.rules:forward-rules-status g) :timers)))))

(test a-run-at-a-flip-instant-sets-the-timer-for-a-flip-still-ahead
  "A flip strictly after its instant is still ahead at it: a strict
gain has not matched, a loss that holds through it has (GH #535)."
  (is (equal '(nil 1) (at-flip-run "instant>")))
  (is (equal '(t 1) (at-flip-run "instant<="))))

(test a-run-at-a-flip-instant-sets-no-timer-for-a-flip-behind-it
  "A flip at its instant has happened by then (GH #535)."
  (is (equal '(t 0) (at-flip-run "instant>=")))
  (is (equal '(nil 0) (at-flip-run "instant<"))))

(test a-production-fires-added-once-per-instantiation-and-lost-once
  (with-rules-graph (g)
    (let ((*fired* '()))
      (with-production ("web-watch" :version "1" :family rt-claim
                                    :body *web-watch-body*
                                    :action (note-firing "web-watch"))
        (graph-db.rules:enable-forward-rules g)
        (commit-runs-web g "h1")
        (is (equal '(:added) (mapcar #'second (fired))))
        (commit-runs-web g "h2")
        (is (equal '(:added :added) (mapcar #'second (fired))))
        (is (= 2 (length (firings g "web-watch"))))
        (retract-claim (runs-web-premise g "h1"))
        (is (equal '(:added :added :lost) (mapcar #'second (fired))))
        (is (equal (third (first (fired))) (third (third (fired)))))
        (is (= 1 (length (firings g "web-watch"))))
        ;; RUN-RULES maintains the firing claims and fires no action.
        (is-true (run-rules-is-quiet g))
        (is (= 3 (length (fired))))))))

(defparameter *heavy-load-body*
  "(claim ?p rt-claim \"host\" ?h \"load\" \"count\" ?n)
   (claim-current ?p) (number> ?n \"400\")")

(defun commit-load (g host load)
  "HOST's load is LOAD, a string, in its own transaction."
  (with-transaction ((graph-db::transaction-manager g))
    (make-rt-claim-binary :graph g :subject-namespace :host
                          :subject-key host :relation "load"
                          :object-namespace :count :object-key load
                          :producer "scan-t" :standing :observed)))

(test a-production-reads-a-number-held-as-a-string-by-value
  "NUMBER>/2 in a body (GH #609): 1000 is over 400 and 45 is not, where
>/2 on the two strings says the opposite; a value that is no number is
left out and the step still runs."
  (with-rules-graph (g)
    (let ((*fired* '()))
      (with-production ("heavy-load" :version "1" :family rt-claim
                                     :body *heavy-load-body*
                                     :action (note-firing "heavy-load"))
        (graph-db.rules:enable-forward-rules g)
        (commit-load g "h1" "1000")
        (commit-load g "h2" "45")
        (commit-load g "h3" "many")
        (commit-load g "h4" "400.5")
        (is (equal '(:added :added) (mapcar #'second (fired))))
        (is (= 2 (length (firings g "heavy-load"))))
        (is-true (run-rules-is-quiet g))))))

(test a-production-survives-a-premise-being-swept-and-re-derived
  "The instantiation key is the premises' identity keys, so a premise
deleted and written again is the same instantiation: the firing claim
is re-opened, not duplicated."
  (with-rules-graph (g)
    (let ((*fired* '()))
      (with-production ("web-watch" :version "1" :family rt-claim
                                    :body *web-watch-body*
                                    :action (note-firing "web-watch"))
        (graph-db.rules:enable-forward-rules g)
        (commit-runs-web g "h1")
        (let ((before (graph-db:id (first (firings g "web-watch")))))
          (with-transaction ((graph-db::transaction-manager g))
            (delete-premise (runs-web-premise g "h1")))
          (is (null (firings g "web-watch")))
          (commit-runs-web g "h1")
          (is (equal '(:added :lost :added) (mapcar #'second (fired))))
          (is (= 1 (length (remove-duplicates (mapcar #'third (fired))
                                              :test #'equal))))
          (is (equalp before
                      (graph-db:id (first (firings g "web-watch"))))))))))

(test a-stored-production-naming-an-unregistered-action-is-refused-at-commit
  (with-rules-graph (g)
    (signals graph-db.rules:rule-compile-error
      (with-transaction ((graph-db::transaction-manager g))
        (graph-db.rules:make-production
         :graph g :name "ghost" :version "1" :family "rt-claim"
         :body *web-watch-body* :salience 0 :writes '()
         :action "nobody")))
    (is (null (graph-db:index-lookup g 'graph-db.rules:production
                                     '(graph-db.rules::name) "ghost")))))

(test a-production-that-writes-then-signals-keeps-both-and-is-reported
  "Review Focus 4: the action's write stands, the firing claim stands,
the failure is on the status, and the next commit's delta is still
processed."
  (with-rules-graph (g)
    (let ((*fired* '()))
      (with-production
          ("web-mark" :version "1" :family rt-claim
                      :body *web-watch-body* :writes '("marked")
                      :action (lambda (event match)
                                (declare (ignore match))
                                (when (eq event :added)
                                  (with-transaction
                                      ((graph-db::transaction-manager g))
                                    (make-rt-claim-unary
                                     :graph g :subject-namespace :host
                                     :subject-key "h1" :relation "marked"
                                     :producer "web-mark"
                                     :standing :inferred))
                                  (error "boom"))))
        (graph-db.rules:enable-forward-rules g)
        (finishes (commit-runs-web g "h1"))
        (is (= 1 (length (claims-touching g 'rt-claim :host "h1"
                                          :role :subject
                                          :relation "marked"))))
        (is (= 1 (length (firings g "web-mark"))))
        (let ((failure (find "web-mark"
                             (getf (graph-db.rules:forward-rules-status g)
                                   :failures)
                             :key #'car :test #'equal)))
          (is (not (null failure)))
          (when failure (is (search "boom" (cdr failure)))))
        (commit-runs-web g "h2")
        (is (= 2 (length (firings g "web-mark"))))))))

(test agenda-order-is-salience-then-epoch
  (with-rules-graph (g)
    (let ((*fired* '()))
      (with-production ("low" :version "1" :family rt-claim
                              :body *web-watch-body* :salience 0
                              :action (note-firing "low"))
        (with-production ("high" :version "1" :family rt-claim
                                 :body *web-watch-body* :salience 10
                                 :action (note-firing "high"))
          (graph-db.rules:enable-forward-rules g)
          (commit-runs-web g "h1")
          (is (equal '("high" "low") (mapcar #'first (fired)))))))))

(test firing-claims-are-readable-and-carry-the-production-version
  (with-rules-graph (g)
    (let ((*fired* '()))
      (with-production ("web-watch" :version "3" :family rt-claim
                                    :body *web-watch-body*
                                    :action (note-firing "web-watch"))
        (graph-db.rules:enable-forward-rules g)
        (commit-runs-web g "h1")
        (let ((f (first (firings g "web-watch"))))
          (is (not (null f)))
          (when f
            (is (string= "web-watch" (claim-relation f)))
            (is (string= "3" (claim-rule-version f)))
            (is (eq :production (claim-subject-namespace f)))
            (is (= 16 (length (claim-subject-key f))))
            (is (every (lambda (ch) (digit-char-p ch 16))
                       (claim-subject-key f)))
            ;; Its provenance names the premise.
            (is (= 1 (length (graph-db.rules:premises-of g f))))))))))

;;; Standing-query equivalence (spec §8, plan Task 9)

(defvar *delivered* '()
  "Agenda deliveries, newest first: (query event key).")

(defun deliver (query)
  (lambda (event match)
    (push (list query event (getf match :key)) *delivered*)))

(defun delivered-keys (query event)
  (loop for (q e k) in *delivered*
        when (and (string= q query) (eq e event)) collect k))

(defparameter *q1-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\")
   (claim-current ?p)")
(defparameter *q2-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" ?a) (claim-current ?p)
   (claim ?u rt-claim \"host\" ?h \"up\" nil nil) (claim-current ?u)")
(defparameter *q3-body*
  "(claim ?u rt-claim \"host\" ?h \"up\" nil nil) (claim-current ?u)")

(defun q1-keys (g)
  (declare (ignore g))
  (mapcar #'claim-identity-key
          (select-flat (?p)
            (claim ?p rt-claim "host" ?h "runs" "app" "web")
            (claim-current ?p))))

(defun joined-keys (claims)
  "CLAIMS' identity keys joined with |, in the order given: a match's
:KEY for those premises in body order (#471)."
  (format nil "~{~A~^|~}" (mapcar #'claim-identity-key claims)))

(defun q2-keys (g)
  (declare (ignore g))
  (mapcar #'joined-keys
          (select (:max-inferences 10000000) (?p ?u)
            (claim ?p rt-claim "host" ?h "runs" "app" ?a) (claim-current ?p)
            (claim ?u rt-claim "host" ?h "up" nil nil) (claim-current ?u))))

(defun q3-keys (g)
  (declare (ignore g))
  (mapcar #'claim-identity-key
          (select-flat (?u)
            (claim ?u rt-claim "host" ?h "up" nil nil)
            (claim-current ?u))))

(defun host-claim (g host relation &optional object)
  (find-if (lambda (c) (or (null object)
                           (string= object (claim-object-key c))))
           (claims-touching g 'rt-claim :host host :role :subject
                            :relation relation)))

(defun standing-query-step (g i)
  "Commit number I of the script: a create, a second create, a
retraction, a commit touching nothing read, a deletion."
  (let ((host (format nil "k~2,'0d" i)))
    (ecase (mod i 5)
      (0 (commit-runs-web g host))
      (1 (with-transaction ((graph-db::transaction-manager g))
           (make-rt-claim-binary :graph g :subject-namespace :host
                                 :subject-key host :relation "runs"
                                 :object-namespace :app :object-key "db"
                                 :producer "scan-t" :standing :observed)))
      (2 (retract-claim (host-claim g (format nil "k~2,'0d" (- i 2))
                                    "runs" "web")))
      (3 (with-transaction ((graph-db::transaction-manager g))
           (make-rt-claim-unary :graph g :subject-namespace :host
                                :subject-key host :relation "noise"
                                :producer "scan-t" :standing :observed)))
      (4 (with-transaction ((graph-db::transaction-manager g))
           (delete-premise (host-claim g host "up")))))))

(defun set-equal-p (a b)
  (and (= (length a) (length (remove-duplicates a :test #'string=)))
       (null (set-exclusive-or a b :test #'string=))))

(test standing-queries-deliver-exactly-the-set-differences-of-full-reevaluation
  "Spec §8: three queries as productions over forty commits; after
each commit the deliveries since the last equal the set differences of
re-evaluating the query from scratch, as sets, with no duplicate."
  (with-rules-graph (g)
    (let ((*delivered* '())
          (mismatches '())
          (total 0))
      (unwind-protect
           (progn
             (graph-db.rules:def-production "q1" :version "1"
               :family rt-claim :body *q1-body* :action (deliver "q1"))
             (graph-db.rules:def-production "q2" :version "1"
               :family rt-claim :body *q2-body* :action (deliver "q2"))
             (graph-db.rules:def-production "q3" :version "1"
               :family rt-claim :body *q3-body* :action (deliver "q3"))
             (seed-keys g 600 :relation "up")       ; q3 exceeds 500 rows
             (graph-db.rules:enable-forward-rules g)
             (is (= 600 (length (firings g "q3"))))
             (setf *delivered* '())
             (let ((prev (list (q1-keys g) (q2-keys g) (q3-keys g))))
               (dotimes (i 40)
                 (setf *delivered* '())
                 (standing-query-step g i)
                 (incf total (length *delivered*))
                 (let ((now (list (q1-keys g) (q2-keys g) (q3-keys g))))
                   (loop for q in '("q1" "q2" "q3")
                         for before in prev
                         for after in now
                         do (let ((added (set-difference after before
                                                         :test #'string=))
                                  (removed (set-difference before after
                                                           :test #'string=)))
                              (unless (and (set-equal-p
                                            (delivered-keys q :added) added)
                                           (set-equal-p
                                            (delivered-keys q :lost) removed))
                                (push (list i q :added added
                                            (delivered-keys q :added)
                                            :removed removed
                                            (delivered-keys q :lost))
                                      mismatches))))
                   (when (= 3 (mod i 5))
                     (is (null *delivered*)))
                   (setf prev now)))))
        (graph-db.rules:undef-production "q1")
        (graph-db.rules:undef-production "q2")
        (graph-db.rules:undef-production "q3"))
      (is (null mismatches) "mismatches: ~S" mismatches)
      (is (plusp total))
      (is-true (run-rules-is-quiet g)))))

;;; Final review fixes (plan ledger, Final:)

(test a-nested-commit-is-drained-by-a-claim-free-outer-commit
  "Review finding 1: the outermost commit drains whatever is queued,
even when it wrote no claim itself."
  (with-rules-graph (g)
    (write-web-hosts g)
    (graph-db.rules:enable-forward-rules g)
    (with-transaction ((graph-db::transaction-manager g))
      (commit-runs-web g "h2")          ; nested: queued, not run
      ;; The outer transaction writes a rule record, not a claim.
      (let ((c (copy (first (graph-db:index-lookup
                             g 'graph-db.rules:rule
                             '(graph-db.rules::name) "web-hosts")))))
        (setf (graph-db.rules:rule-version c) "2")
        (save c)))
    (is (equal '("h2") (mapcar #'claim-object-key
                               (derived g 'rt-claim "web-hosts"))))
    (is (eql 0 (getf (graph-db.rules:forward-rules-status g)
                     :queue-depth)))))

(test a-retried-derive-starts-its-change-list-afresh
  "Review finding 2: the derive thunk a VALIDATION-CONFLICT re-runs
clears the changes its aborted attempt noted, so a step never reports
an uncommitted claim or fires an action twice."
  (with-rules-graph (g)
    (seed g)
    (let ((r (write-web-hosts g)))
      (let ((graph-db.rules::*forward-changes*
              (list (cons :stale-from-an-aborted-attempt 1))))
        (graph-db.rules:run-rule g r)
        (is (= 2 (length graph-db.rules::*forward-changes*)))
        (is (notany (lambda (ch) (eq :stale-from-an-aborted-attempt
                                     (car ch)))
                    graph-db.rules::*forward-changes*))))))

(defparameter *echo-body*
  "(claim ?p rt-claim \"host\" ?h \"ping\" nil nil) (claim-current ?p)")

(test a-step-that-never-quiesces-is-stopped-at-the-rounds-bound
  "Review finding 3 (spec §4.3): an action that keeps writing what it
reads cannot pin the committing thread; the step stops after
*RULES-MAX-ROUNDS* drains and the status says so."
  (with-rules-graph (g)
    (let ((*fired* '())
          (graph-db.rules:*rules-max-rounds* 5))
      (with-production
          ("echo" :version "1" :family rt-claim :body *echo-body*
                  :writes '()
                  :action (lambda (event match)
                            (when (eq event :added)
                              (push (list "echo" event (getf match :key))
                                    *fired*)
                              (with-transaction
                                  ((graph-db::transaction-manager g))
                                (make-rt-claim-unary
                                 :graph g :subject-namespace :host
                                 :subject-key (format nil "h~D"
                                                      (length *fired*))
                                 :relation "ping" :producer "echo"
                                 :standing :inferred)))))
        (graph-db.rules:enable-forward-rules g)
        (finishes
          (with-transaction ((graph-db::transaction-manager g))
            (make-rt-claim-unary :graph g :subject-namespace :host
                                 :subject-key "h0" :relation "ping"
                                 :producer "scan-t" :standing :observed)))
        (let ((status (graph-db.rules:forward-rules-status g)))
          (is (<= (length *fired*) 7))
          (is (find :rounds (getf status :failures) :key #'car))
          (is (eql 0 (getf status :queue-depth)))
          (is-false (getf status :running-p)))))))

;;; A match's bindings and premises, the body-ordered instantiation
;;; key, MATCH-ROW and FIND-PRODUCTION (#466, #471)

(defvar *matches* '()
  "Full deliveries, newest first: (name event match).")

(defun note-match (name)
  (lambda (event match) (push (list name event match) *matches*)))

(defun matches (name &optional event)
  "The matches delivered to production NAME, oldest first, EVENT's only
when given."
  (loop for (n e m) in (reverse *matches*)
        when (and (string= n name) (or (null event) (eq e event)))
          collect m))

(defun binding-names (match)
  (mapcar #'car (getf match :bindings)))

(defun binding (match name)
  (cdr (assoc name (getf match :bindings) :test #'string=)))

(defun relation-of (x)
  (and x (claim-relation x)))

(defun commit-host-claim (g host relation producer &optional object)
  "One claim about HOST by PRODUCER, binary when OBJECT (an app) is
given, in its own transaction.  Returns nothing."
  (with-transaction ((graph-db::transaction-manager g))
    (if object
        (make-rt-claim-binary :graph g :subject-namespace :host
                              :subject-key host :relation relation
                              :object-namespace :app :object-key object
                              :producer producer :standing :observed)
        (make-rt-claim-unary :graph g :subject-namespace :host
                             :subject-key host :relation relation
                             :producer producer :standing :observed))))

(defparameter *runs-app-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" ?a) (claim-current ?p)")

(test a-match-carries-every-body-variable-in-first-appearance-order
  "#466 item 1: :BINDINGS is the body's variables, premises included,
and nothing synthesised."
  (with-rules-graph (g)
    (let ((*matches* '()))
      (with-production ("row" :version "1" :family rt-claim
                              :body *runs-app-body*
                              :action (note-match "row"))
        (graph-db.rules:enable-forward-rules g)
        (commit-runs-web g "h1")
        (let ((m (first (matches "row" :added))))
          (is (equal '("?P" "?H" "?A") (binding-names m)))
          (is (equal (claim-identity-key (runs-web-premise g "h1"))
                     (and (binding m "?P")
                          (claim-identity-key (binding m "?P")))))
          (is (equal "h1" (binding m "?H")))
          (is (equal "web" (binding m "?A"))))))))

(defparameter *runs-and-up-body*
  "(claim ?a rt-claim \"host\" ?h \"runs\" \"app\" \"web\")
   (claim ?b rt-claim \"host\" ?h \"up\" nil nil)")

(test premises-pair-with-their-own-variables-whatever-the-key-order
  "#466 item 2: ?a is the runs claim and ?b the up claim whichever
producer's identity key sorts first, and :PREMISES are in body order."
  (with-rules-graph (g)
    (let ((*matches* '()))
      (with-production ("pair" :version "1" :family rt-claim
                               :body *runs-and-up-body*
                               :action (note-match "pair"))
        (graph-db.rules:enable-forward-rules g)
        (commit-host-claim g "h1" "runs" "z-scan" "web")
        (commit-host-claim g "h1" "up" "a-scan")
        (commit-host-claim g "h2" "runs" "a-scan" "web")
        (commit-host-claim g "h2" "up" "z-scan")
        (is (= 2 (length (matches "pair" :added))))
        (dolist (m (matches "pair" :added))
          (is (equal "runs" (relation-of (binding m "?A"))))
          (is (equal "up" (relation-of (binding m "?B"))))
          (is (equal '("runs" "up")
                     (mapcar #'relation-of (getf m :premises)))))))))

(defparameter *self-join-body*
  "(claim ?a rt-claim \"host\" ?h \"up\" nil nil) (claim-current ?a)
   (claim ?b rt-claim \"host\" ?h \"up\" nil nil) (claim-current ?b)")

(defun self-join-rows (g)
  (declare (ignore g))
  (mapcar #'joined-keys
          (select (:max-inferences 10000000) (?a ?b)
            (claim ?a rt-claim "host" ?h "up" nil nil) (claim-current ?a)
            (claim ?b rt-claim "host" ?h "up" nil nil) (claim-current ?b))))

(defun up-claim-by (g host producer)
  (find producer (claims-touching g 'rt-claim :host host :role :subject
                                  :relation "up")
        :key #'claim-producer :test #'string=))

(test a-self-join-delivers-one-firing-per-row
  "#471: the instantiation key keeps body position, so (a,b) and (b,a)
are two instantiations; a retraction loses one firing per row; a
premise deleted and re-written re-opens its firings; a reopened store
keeps refraction."
  (with-rules-graph-dir (g dir)
    (let ((*matches* '()))
      (unwind-protect
           (progn
             (graph-db.rules:def-production "self" :version "1"
               :family rt-claim :body *self-join-body*
               :action (note-match "self"))
             (graph-db.rules:enable-forward-rules g)
             (commit-host-claim g "h1" "up" "scan-a")
             (commit-host-claim g "h1" "up" "scan-b")
             (is (= 4 (length (self-join-rows g))))
             (is (= 4 (length (firings g "self"))))
             (is (set-equal-p (self-join-rows g)
                              (mapcar (lambda (m) (getf m :key))
                                      (matches "self" :added))))
             (dolist (m (matches "self" :added))
               (is (equal (getf m :key)
                          (joined-keys (list (binding m "?A")
                                             (binding m "?B"))))))
             (retract-claim (up-claim-by g "h1" "scan-b"))
             (is (= 1 (length (self-join-rows g))))
             (is (= 3 (length (matches "self" :lost))))
             (is (= 1 (length (firings g "self"))))
             (is-true (run-rules-is-quiet g))
             (let ((all-before (claims-by-producer g 'graph-db.rules:firing
                                                   "production/self")))
               (is (= 4 (length all-before)))
               (with-transaction ((graph-db::transaction-manager g))
                 (delete-premise (up-claim-by g "h1" "scan-b")))
               (commit-host-claim g "h1" "up" "scan-b")
               (is (= 4 (length (firings g "self"))))
               (is (= 4 (length (claims-by-producer
                                 g 'graph-db.rules:firing
                                 "production/self"))))
               (is (= 7 (length (matches "self" :added))))
               (is-true (run-rules-is-quiet g)))
             (close-graph g)
             (let ((g2 (open-graph *graph-name* (namestring dir)))
                   (delivered (length *matches*)))
               (unwind-protect
                    (let ((graph-db:*graph* g2))
                      (graph-db.rules:enable-forward-rules g2)
                      (is (= 4 (length (firings g2 "self"))))
                      (is (= delivered (length *matches*)))
                      (is-true (run-rules-is-quiet g2)))
                 (close-graph g2))))
        (graph-db.rules:undef-production "self")))))

(defparameter *any-variable-body*
  "(claim ?c rt-claim \"host\" ?instantiation-key \"runs\" \"app\" \"web\")
   (claim-current ?c)")

(test a-production-body-may-name-any-variable
  "#466 item 3: ?c and ?instantiation-key are the author's."
  (with-rules-graph (g)
    (let ((*matches* '()))
      (with-production ("anyvar" :version "1" :family rt-claim
                                 :body *any-variable-body*
                                 :action (note-match "anyvar"))
        (graph-db.rules:enable-forward-rules g)
        (commit-runs-web g "h1")
        (is (= 1 (length (matches "anyvar" :added))))
        (let ((m (first (matches "anyvar" :added))))
          (is (equal '("?C" "?INSTANTIATION-KEY") (binding-names m)))
          (is (equal "h1" (binding m "?INSTANTIATION-KEY"))))))))

(defun production-refusal (g name body &key writes)
  "The reason COMPILE-PRODUCTION refuses BODY under NAME, or NIL."
  (unwind-protect
       (progn
         (graph-db.rules:def-production name :version "1" :family rt-claim
           :body body :writes writes :action (lambda (e m) (list e m)))
         (handler-case (progn (graph-db.rules:compile-production g name)
                              nil)
           (graph-db.rules:rule-compile-error (c)
             (graph-db.rules:rule-compile-error-reason c))))
    (graph-db.rules:undef-production name)))

(test production-refusals-name-the-documented-rule
  "#466 item 4: no claim/7 goal, nine premises, and a claim read only
under OR each refuse in the documented words, not as an unbound head
key."
  (with-rules-graph (g)
    (is (search "needs a claim/7 goal"
                (production-refusal g "none" "(= ?x 1)")))
    (is (search "at most eight"
                (production-refusal
                 g "nine"
                 (format nil "~{(claim ?p~D rt-claim \"host\" ?h \"up\" ~
nil nil)~^ ~}" '(1 2 3 4 5 6 7 8 9)))))
    (is (search "needs a claim/7 goal"
                (production-refusal
                 g "orred"
                 "(or (claim ?a rt-claim \"host\" ?h \"a\" nil nil)
                      (claim ?a rt-claim \"host\" ?h \"b\" nil nil))")))))

(defun match-rows (name)
  (mapcar (lambda (m) (nth-value 1 (graph-db.rules:match-row m)))
          (matches name :added)))

(test match-row-agrees-with-the-guarded-runner-cell-for-cell
  "#466 item 6: MATCH-ROW renders a match as RUN-GUARDED-PROLOG :DATA
renders that solution, for a single premise, a join and a self-join."
  (with-rules-graph (g)
    (let ((*matches* '()))
      (with-production ("row" :version "1" :family rt-claim
                              :body *runs-app-body*
                              :action (note-match "row"))
        (with-production ("pair" :version "1" :family rt-claim
                                 :body *runs-and-up-body*
                                 :action (note-match "pair"))
          (with-production ("self" :version "1" :family rt-claim
                                   :body *self-join-body*
                                   :action (note-match "self"))
            (graph-db.rules:enable-forward-rules g)
            (commit-host-claim g "h1" "runs" "z-scan" "web")
            (commit-host-claim g "h1" "up" "a-scan")
            (commit-host-claim g "h1" "up" "scan-b")
            (commit-host-claim g "h2" "runs" "a-scan" "db")
            (loop for (name body) in (list (list "row" *runs-app-body*)
                                           (list "pair" *runs-and-up-body*)
                                           (list "self" *self-join-body*))
                  do (multiple-value-bind (cols rows)
                         (graph-db.query:run-guarded-prolog body g)
                       (is (plusp (length rows)) "~A: no rows" name)
                       (is (equal cols
                                  (nth-value 0 (graph-db.rules:match-row
                                                (first (matches name
                                                                :added)))))
                           "~A: columns" name)
                       (is (null (set-exclusive-or rows (match-rows name)
                                                   :test #'equal))
                           "~A: rows ~S vs matches ~S" name rows
                           (match-rows name))))))))))

(test find-production-answers-the-stored-record-or-nil
  "#466 item 7."
  (with-rules-graph (g)
    (is (null (graph-db.rules:find-production g "stored")))
    (setf (gethash "stored-action" graph-db.rules:*production-actions*)
          (lambda (e m) (list e m)))
    (unwind-protect
         (progn
           (with-transaction ((graph-db::transaction-manager g))
             (graph-db.rules:make-production
              :graph g :name "stored" :version "1" :family "rt-claim"
              :body *runs-app-body* :salience 0 :writes '()
              :action "stored-action"))
           (let ((p (graph-db.rules:find-production g "stored")))
             (is (graph-db.rules:production-p p))
             (is (equal "stored" (and p (graph-db.rules:production-name p))))
             (with-transaction ((graph-db::transaction-manager g))
               (mark-deleted p)))
           (is (null (graph-db.rules:find-production g "stored"))))
      (remhash "stored-action" graph-db.rules:*production-actions*))))

;;; A free relation under a literal family (#469)

(defparameter *family-wide-body*
  "(claim ?p rt-claim \"host\" ?k ?r ?ons ?ok) (claim-current ?p)")

(defparameter *flag-from-up-head*
  "(claim ?c rt-claim \"host\" ?k \"flag\" nil nil)")
(defparameter *flag-from-up-body*
  "(claim ?p rt-claim \"host\" ?k \"up\" nil nil) (claim-current ?p)")

(test a-family-wide-read-fires-on-every-relation-of-the-family
  "#469: a production over every relation of rt-claim under host
compiles, fires :added on a claim of any relation -- a derived one in
the same step included, so it is stratified after the rule deriving
it -- and :lost on a retraction."
  (with-rules-graph (g)
    (let ((*matches* '()))
      (unwind-protect
           (progn
             (graph-db.rules:def-rule "flag-from-up" :version "1"
               :family rt-claim :head *flag-from-up-head*
               :body *flag-from-up-body*)
             (with-production ("wide" :version "1" :family rt-claim
                                      :body *family-wide-body*
                                      :action (note-match "wide"))
               (graph-db.rules:enable-forward-rules g)
               (commit-host-claim g "h1" "up" "scan-a")
               (is (equal '("flag" "up")
                          (sort (mapcar (lambda (m) (binding m "?R"))
                                        (matches "wide" :added))
                                #'string<)))
               (commit-host-claim g "h2" "runs" "scan-a" "web")
               (is (equal '("runs")
                          (mapcar (lambda (m) (binding m "?R"))
                                  (nthcdr 2 (matches "wide" :added)))))
               (is (equal '("web")
                          (mapcar (lambda (m) (binding m "?OK"))
                                  (nthcdr 2 (matches "wide" :added)))))
               (retract-claim (up-claim-by g "h1" "scan-a"))
               (is (= 2 (length (matches "wide" :lost))))
               (is (= 1 (length (firings g "wide"))))
               (is-true (run-rules-is-quiet g))))
        (graph-db.rules:undef-rule "flag-from-up")))))

(test a-claim-of-another-family-does-not-touch-a-family-wide-read
  (with-rules-graph (g)
    (let ((*matches* '()))
      (with-production ("wide" :version "1" :family rt-claim
                               :body *family-wide-body*
                               :action (note-match "wide"))
        (graph-db.rules:enable-forward-rules g)
        (with-transaction ((graph-db::transaction-manager g))
          (make-rtt-claim-binary :graph g :subject-namespace :host
                                 :subject-key "h1" :relation "runs"
                                 :object-namespace :app :object-key "web"
                                 :producer "deploy" :standing :observed
                                 :extent (interval (ts 2026 2 1)
                                                   (ts 2026 6 30))))
        (is (null (matches "wide")))
        (is (null (firings g "wide")))
        (is-true (run-rules-is-quiet g))))))

(test a-free-relation-stays-refused-without-a-literal-family-and-namespace
  "#469: the family unbound, or the namespace unbound, is still the
every-relation refusal."
  (with-rules-graph (g)
    (is (search "bind the relation"
                (production-refusal
                 g "nofam" "(claim ?p ?f \"host\" ?k ?r nil nil)")))
    (is (search "bind the relation"
                (production-refusal
                 g "nons" "(claim ?p rt-claim ?ns ?k ?r nil nil)")))))

(test a-family-wide-read-is-checked-against-a-writes-family
  "#469: a write names its family as (\"family\" \"relation\"); one in
another family compiles beside the read, one in the read family is
\"reads what it writes\", a bare relation is asked for its family."
  (with-rules-graph (g)
    (flet ((refusal (name writes)
             (unwind-protect
                  (progn
                    (graph-db.rules:def-production name :version "1"
                      :family rt-claim :body *family-wide-body*
                      :writes writes :action (lambda (e m) (list e m)))
                    (handler-case
                        (progn (graph-db.rules:compile-production g name)
                               nil)
                      (graph-db.rules:rule-compile-error (c)
                        (graph-db.rules:rule-compile-error-reason c))))
               (graph-db.rules:undef-production name))))
      (is (null (refusal "other" '(("rtt-claim" "flag")))))
      (is (search "reads what it writes"
                  (refusal "own" '(("rt-claim" "flag")))))
      (is (search "family" (refusal "bare" '("flag")))))))

(test a-write-of-the-declared-relation-into-another-family-is-reported
  "#469: the run-time check reads a pair-shaped write as family and
relation, so the declared relation written into a family other than
the declared one is outside the writes."
  (with-rules-graph (g)
    (with-production ("wide-writer" :version "1" :family rt-claim
                                    :body *family-wide-body*
                                    :writes '(("rtt-claim" "flag"))
                                    :action
                                    (lambda (event match)
                                      (declare (ignore match))
                                      (when (eq event :added)
                                        (with-transaction
                                            ((graph-db::transaction-manager
                                              g))
                                          (make-rtu-claim-unary
                                           :graph g :subject-namespace :host
                                           :subject-key "h1"
                                           :relation "flag"
                                           :producer "wide-writer"
                                           :standing :inferred)))))
      (graph-db.rules:enable-forward-rules g)
      (commit-host-claim g "h1" "up" "scan-a")
      (let ((failure (find "wide-writer"
                           (getf (graph-db.rules:forward-rules-status g)
                                 :failures)
                           :key #'car :test #'equal)))
        (is (not (null failure)))
        (when failure
          (is (search "outside its writes" (cdr failure))))))))

(defparameter *seen-head*
  "(claim ?c rtu-claim \"host\" ?k \"seen\" nil nil)")

(test a-def-rule-reads-a-family-wide-under-the-same-rules
  "#469: a plain rule whose head is in another family reads rt-claim
wide and derives from a claim of any relation; one whose head is in the
read family is refused."
  (with-rules-graph (g)
    (unwind-protect
         (progn
           (graph-db.rules:def-rule "seen" :version "1" :family rtu-claim
             :head *seen-head* :body *family-wide-body*)
           (graph-db.rules:enable-forward-rules g)
           (commit-host-claim g "h1" "up" "scan-a")
           (commit-host-claim g "h2" "runs" "scan-a" "web")
           (is (equal '("h1" "h2")
                      (sort (mapcar #'claim-subject-key
                                    (derived g 'rtu-claim "seen"))
                            #'string<)))
           (is-true (run-rules-is-quiet g)))
      (graph-db.rules:undef-rule "seen"))
    (signals graph-db.rules:rule-compile-error
      (graph-db.rules:compile-rule
       g (spec :name "own-family" :version "1" :family "rt-claim"
               :head *flag-from-up-head* :body *family-wide-body*)))))

;;; Standing queries: which bodies deliver exactly their rows (#470)

(defparameter *admitted-bodies*
  (list *runs-app-body* *runs-and-up-body* *self-join-body*
        *family-wide-body*
        "(claim ?u rt-claim \"host\" ?h \"up\" nil nil) (claim-current ?u)
         (not (claim ?d rt-claim \"host\" ?h \"down\" nil nil))"
        "(claim ?u rt-claim \"host\" ?h \"up\" nil nil) (claim-current ?u)
         (> ?h \"k10\")"
        "(claim ?u rt-claim \"host\" ?h \"up\" nil nil)
         (claim-standing ?u \"observed\")"
        "(claim ?u rt-claim \"host\" ?h \"up\" nil nil)
         (claim-producer ?u ?who) (claim-relation ?u ?r)"
        "(claim ?u rt-claim \"host\" ?h \"up\" nil nil)
         (claim-absent ?a rt-claim \"host\" ?h \"down\" nil nil)"
        "(claim ?u rt-claim \"host\" ?h \"up\" nil nil)
         (once (or (= ?x \"a\") (= ?x \"b\")))"
        "(claim ?u rt-claim \"host\" ?h \"up\" nil nil)
         (not (or (= ?h \"zz\") (= ?h \"zy\")))"
        "(claim ?u rt-claim \"host\" ?h \"up\" nil nil)
         (if (> ?h \"a\") (= ?x 1) (= ?x 2))"
        "(claim ?u rt-claim \"host\" ?h \"up\" nil nil)
         (claim-recorded-at ?u \"2026-01-01T00:00:00Z\")")
  "Bodies STANDING-QUERY-PROBLEMS admits: a production over each
delivers exactly the query's rows.")

(defparameter *refused-bodies*
  '(("(claim ?p rt-claim \"host\" ?h \"up\" nil nil) (claim-producer ?x \"p\")"
     "claim-producer")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil) (claim-standing ?p ?s)"
     "claim-standing")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
      (or (claim ?q rt-claim \"host\" ?h \"a\" nil nil)
          (claim ?q rt-claim \"host\" ?h \"b\" nil nil))"
     "or")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
      (once (claim ?q rt-claim \"host\" ?h \"b\" nil nil))"
     "once")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil) (retract ?p)" "retract")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil) (write ?h)" "write")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil) (read ?x)" "read")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil) (trigger \"x\")"
     "trigger")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil) (repeat)" "repeat")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil) (is-a ?p rt-claim)"
     "is-a")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
      (node-slot-value ?p \"standing\" ?s)" "node-slot-value")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil) (claimed ?p ?a ?b ?c)"
     "claimed")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
      (claim-valid-from ?p ?from)" "claim-valid-from")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
      (now ?t) (claim-recorded-at ?p ?r) (instant< ?r ?t)" "now")
    ("(= ?x 1)" "claim/7")
    ("(claim ?p rt-claim \"host\" ?h ?r nil nil)
      (claim ?q ?f \"host\" ?h \"up\" nil nil)" "relation")
    ;; Kevin's review (#470): rows a production cannot hold.
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
      (or (= ?x \"a\") (= ?x \"b\"))" "or")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
      (if (> ?h \"a\") (or (= ?x 1) (= ?x 2)) (= ?x 3))" "or")
    ("(claim ?a rt-claim \"host\" ?h \"up\" nil nil)
      (claim ?b rt-claim \"host\" ?h \"up\" nil nil) (unique ?a)" "unique")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
      (claim-recorded-at ?p ?r)" "claim-recorded-at")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
      (claim-rule-version ?p ?v)" "claim-rule-version")
    ("(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
      (not (claim ?q rt-claim \"host\" ?h ?r nil nil))" "relation"))
  "Bodies STANDING-QUERY-PROBLEMS refuses, each with a word its reason
must carry: the issue's table (#470) and the admitted list's edges.")

(test standing-query-problems-admits-and-refuses-as-documented
  (with-rules-graph (g)
    (dolist (body *admitted-bodies*)
      (is (null (graph-db.rules:standing-query-problems body g))
          "admitted body refused: ~A~%~S" body
          (graph-db.rules:standing-query-problems body g)))
    (loop for (body word) in *refused-bodies*
          do (let ((problems (graph-db.rules:standing-query-problems body g)))
               (is (and problems
                        (some (lambda (p) (search word p)) problems))
                   "~A: expected a reason naming ~A, got ~S"
                   body word problems)))))

(defun guarded-rows (body g)
  (nth-value 1 (graph-db.query:run-guarded-prolog
                body g :max-inferences 10000000)))

(test a-refused-body-misses-rows-a-production-cannot-deliver
  "#470: three of the table's rows shown missing -- a generator over
the producer index, a mutable slot read into the row, a claim read
under OR -- each as a query whose rows change with no action call."
  (with-rules-graph (g)
    (let ((*matches* '())
          (producer-body
            "(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
             (claim-producer ?x \"p\")")
          (standing-body
            "(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
             (claim-standing ?p ?s)")
          (or-body
            "(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
             (or (claim ?q rt-claim \"host\" ?h \"a\" nil nil)
                 (claim ?q rt-claim \"host\" ?h \"b\" nil nil))"))
      (with-production ("gen" :version "1" :family rt-claim
                              :body producer-body :action (note-match "gen"))
        (with-production ("mut" :version "1" :family rt-claim
                                :body standing-body
                                :action (note-match "mut"))
          (with-production ("orred" :version "1" :family rt-claim
                                    :body or-body
                                    :action (note-match "orred"))
            (graph-db.rules:enable-forward-rules g)
            (commit-host-claim g "h1" "up" "scan-t")
            (commit-host-claim g "h1" "noise" "p")
            ;; The up commit found no claim by p yet, and p's commits
            ;; touch nothing the body reads: rows 1, then 2, calls 0.
            (is (= 1 (length (guarded-rows producer-body g))))
            (is (null (matches "gen")))
            (commit-host-claim g "h2" "other" "p")
            (is (= 2 (length (guarded-rows producer-body g))))
            (is (null (matches "gen")))
            (let ((before (guarded-rows standing-body g)))
              (with-transaction ((graph-db::transaction-manager g))
                (let ((copy (graph-db::copy (up-claim-by g "h1" "scan-t"))))
                  (setf (claim-standing copy) :inferred)
                  (graph-db::save copy)))
              (is (not (equal before (guarded-rows standing-body g))))
              (is (= 1 (length (matches "mut")))))
            (is (null (guarded-rows or-body g)))
            (commit-host-claim g "h1" "b" "scan-t")
            (is (= 1 (length (guarded-rows or-body g))))
            (is (null (matches "orred")))))))))

(defparameter *or-body*
  "(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
   (or (= ?x \"a\") (= ?x \"b\"))")

(test an-or-outside-once-yields-rows-a-production-cannot-hold
  "Review of #470: an OR with two true branches is two rows of the
query and one instantiation of the production."
  (with-rules-graph (g)
    (let ((*matches* '()))
      (with-production ("orrows" :version "1" :family rt-claim
                                 :body *or-body* :action (note-match "orrows"))
        (graph-db.rules:enable-forward-rules g)
        (commit-host-claim g "h1" "up" "scan-t")
        (is (= 2 (length (guarded-rows *or-body* g))))
        (is (= 1 (length (matches "orrows" :added))))
        (is (some (lambda (r) (search "(or " r))
                  (graph-db.rules:standing-query-problems *or-body* g)))))))

(defparameter *unique-body*
  "(claim ?a rt-claim \"host\" ?h \"up\" nil nil)
   (claim ?b rt-claim \"host\" ?h \"up\" nil nil) (unique ?a)")

(test unique-keeps-a-seen-table-across-the-querys-solutions
  "Review of #470: UNIQUE/1 passes each ?a once per query, but once per
instantiation under a production."
  (with-rules-graph (g)
    (let ((*matches* '()))
      (with-production ("uniq" :version "1" :family rt-claim
                               :body *unique-body* :action (note-match "uniq"))
        (graph-db.rules:enable-forward-rules g)
        (commit-host-claim g "h1" "up" "scan-a")
        (commit-host-claim g "h1" "up" "scan-b")
        (is (= 2 (length (guarded-rows *unique-body* g))))
        (is (< 2 (length (matches "uniq" :added))))
        (is (some (lambda (r) (search "(unique " r))
                  (graph-db.rules:standing-query-problems *unique-body* g)))))))

(defparameter *recorded-at-body*
  "(claim ?p rt-claim \"host\" ?h \"up\" nil nil) (claim-recorded-at ?p ?r)")

(test claim-recorded-at-moves-when-a-premise-is-re-opened
  "Review of #470: a retraction and a re-open move the premise's
recorded-at; the query's cell moves and the production, whose
instantiation is unchanged, delivers nothing."
  (with-rules-graph (g)
    (let ((*matches* '()))
      (with-production ("rec" :version "1" :family rt-claim
                              :body *recorded-at-body*
                              :action (note-match "rec"))
        (graph-db.rules:enable-forward-rules g)
        (commit-host-claim g "h1" "up" "scan-t")
        (let ((before (guarded-rows *recorded-at-body* g)))
          (sleep 1.1)
          (retract-claim (up-claim-by g "h1" "scan-t"))
          (reopen-claim-in g (up-claim-by g "h1" "scan-t"))
          (is (= 1 (length before)))
          (is (not (equal before (guarded-rows *recorded-at-body* g))))
          (is (= 1 (length (matches "rec"))))
          (is (some (lambda (r) (search "(claim-recorded-at " r))
                    (graph-db.rules:standing-query-problems
                     *recorded-at-body* g))))))))

(defparameter *rule-version-body*
  "(claim ?p rt-claim \"host\" ?h \"up\" nil nil) (claim-rule-version ?p ?v)")

(test claim-rule-version-moves-on-an-in-place-save
  "Review of #470: an in-place save changes the premise's rule-version;
the query's cell moves and the production delivers nothing."
  (with-rules-graph (g)
    (let ((*matches* '()))
      (with-production ("ver" :version "1" :family rt-claim
                              :body *rule-version-body*
                              :action (note-match "ver"))
        (graph-db.rules:enable-forward-rules g)
        (commit-host-claim g "h1" "up" "scan-t")
        (let ((before (guarded-rows *rule-version-body* g)))
          (with-transaction ((graph-db::transaction-manager g))
            (let ((copy (graph-db::copy (up-claim-by g "h1" "scan-t"))))
              (setf (claim-rule-version copy) "2")
              (graph-db::save copy)))
          (is (= 1 (length before)))
          (is (not (equal before (guarded-rows *rule-version-body* g))))
          (is (= 1 (length (matches "ver"))))
          (is (some (lambda (r) (search "(claim-rule-version " r))
                    (graph-db.rules:standing-query-problems
                     *rule-version-body* g))))))))

(test a-not-over-a-family-wide-read-gets-a-reason
  "Review of #470: COMPILE-RULE refuses a negated goal with its relation
unbound, so STANDING-QUERY-PROBLEMS must not promise delivery."
  (with-rules-graph (g)
    (let ((body "(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
                 (not (claim ?q rt-claim \"host\" ?h ?r nil nil))"))
      (is (search "relation" (production-refusal g "notwide" body)))
      (is (some (lambda (r) (search "(not " r))
                (graph-db.rules:standing-query-problems body g))))))

(defvar *rows* (make-hash-table :test 'equal)
  "Firing object key -> the row delivered with its :ADDED.")

(defvar *row-deliveries* '()
  "Row deliveries, newest first: (query event cells).")

(defun deliver-row (query)
  "An action remembering each :ADDED row by (query . instantiation),
since productions over the same premises share the instantiation."
  (lambda (event match)
    (let ((key (cons query (claim-object-key (getf match :firing)))))
      (ecase event
        (:added (let ((cells (nth-value 1 (graph-db.rules:match-row match))))
                  (setf (gethash key *rows*) cells)
                  (push (list query :added cells) *row-deliveries*)))
        (:lost (push (list query :lost (gethash key *rows* :unknown))
                     *row-deliveries*))))))

(defun delivered-rows (query event)
  (loop for (q e cells) in *row-deliveries*
        when (and (string= q query) (eq e event)) collect cells))

(defun rows-equal-p (a b)
  (and (= (length a) (length (remove-duplicates a :test #'equal)))
       (null (set-exclusive-or a b :test #'equal))))

(defparameter *row-queries*
  '(("join" . "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" ?a)
                (claim-current ?p)
                (claim ?u rt-claim \"host\" ?h \"up\" nil nil)
                (claim-current ?u)")
    ("not" . "(claim ?u rt-claim \"host\" ?h \"up\" nil nil) (claim-current ?u)
               (not (claim ?d rt-claim \"host\" ?h \"down\" nil nil))")
    ("cmp" . "(claim ?u rt-claim \"host\" ?h \"up\" nil nil) (claim-current ?u)
               (> ?h \"k10\")")
    ("standing" . "(claim ?u rt-claim \"host\" ?h \"up\" nil nil)
                    (claim-current ?u) (claim-standing ?u \"observed\")")
    ("wide" . "(claim ?p rt-claim \"host\" ?k ?r ?ons ?ok) (claim-current ?p)"))
  "Design §8's equivalence test, over rows (#470): a join, a NOT, a
comparison, a standing filter and a family-wide read.")

(defun row-query-step (g i)
  "Commit I of the script: hosts k00, k08, ... live a full life -- up,
runs web, a second up by another producer, down, the first up
retracted, the second up's standing changed, the second up deleted --
and every eighth commit is noise under host."
  (flet ((host (n) (format nil "k~2,'0d" (max 0 n))))
    (ecase (mod i 8)
      (0 (commit-host-claim g (host i) "up" "scan-t"))
      (1 (commit-host-claim g (host (- i 1)) "runs" "scan-t" "web"))
      (2 (with-transaction ((graph-db::transaction-manager g))
           (make-rt-claim-unary :graph g :subject-namespace :host
                                :subject-key (host (- i 2)) :relation "up"
                                :producer "other" :standing :inferred)))
      (3 (commit-host-claim g (host (- i 3)) "down" "scan-t"))
      (4 (retract-claim (up-claim-by g (host (- i 4)) "scan-t")))
      (5 (with-transaction ((graph-db::transaction-manager g))
           (let ((copy (graph-db::copy (up-claim-by g (host (- i 5))
                                                    "other"))))
             (setf (claim-standing copy) :observed)
             (graph-db::save copy))))
      (6 (with-transaction ((graph-db::transaction-manager g))
           (delete-premise (up-claim-by g (host (- i 6)) "other"))))
      (7 (commit-host-claim g (host i) "noise" "scan-t")))))

(test standing-queries-deliver-exactly-the-row-differences-of-full-reevaluation
  "Design §8 over rows, not keys (#470): after each commit the rows
delivered as :ADDED and :LOST equal the set differences of the query's
rows before and after, cell for cell, with no duplicate; retractions,
deletions and a slot update included."
  (with-rules-graph (g)
    (let ((*rows* (make-hash-table :test 'equal))
          (*row-deliveries* '())
          (mismatches '())
          (total 0))
      (unwind-protect
           (progn
             (loop for (name . body) in *row-queries*
                   do (graph-db.rules:def-production name :version "1"
                        :family rt-claim :body body
                        :action (deliver-row name)))
             (graph-db.rules:enable-forward-rules g)
             (let ((prev (loop for (nil . body) in *row-queries*
                               collect (guarded-rows body g))))
               (dotimes (i 40)
                 (setf *row-deliveries* '())
                 (row-query-step g i)
                 (incf total (length *row-deliveries*))
                 (let ((now (loop for (nil . body) in *row-queries*
                                  collect (guarded-rows body g))))
                   (loop for (name . nil) in *row-queries*
                         for before in prev
                         for after in now
                         do (let ((added (set-difference after before
                                                         :test #'equal))
                                  (removed (set-difference before after
                                                           :test #'equal)))
                              (unless (and (rows-equal-p
                                            (delivered-rows name :added)
                                            added)
                                           (rows-equal-p
                                            (delivered-rows name :lost)
                                            removed))
                                (push (list i name :added added
                                            (delivered-rows name :added)
                                            :removed removed
                                            (delivered-rows name :lost))
                                      mismatches))))
                   (setf prev now)))))
        (loop for (name . nil) in *row-queries*
              do (graph-db.rules:undef-production name)))
      (is (null mismatches) "mismatches: ~S" mismatches)
      (is (< 40 total))
      (is-true (run-rules-is-quiet g)))))

(defun registered-functors ()
  "Every registered Prolog functor, as the GUI inventory spells them:
lowercase name/arity, interned keys only."
  (let ((names '()))
    (flet ((collect (table)
             (maphash (lambda (key value)
                        (declare (ignore value))
                        (when (and (symbolp key) (symbol-package key))
                          (pushnew (string-downcase (symbol-name key))
                                   names :test #'string=)))
                      table)))
      (collect graph-db::*prolog-global-functors*)
      (collect graph-db::*user-functors*))
    (sort names #'string<)))

(test every-registered-functor-has-a-standing-query-class
  "#470: the classification lives with the functor inventory, so a new
functor chooses whether a standing query may say it.  This suite's own
test functors are the only exceptions."
  (let* ((classified
           (mapcar #'car graph-db.rules:*standing-query-functor-classes*))
         (unclassified
           (set-difference
            (set-difference (registered-functors) classified
                            :test #'string=)
            '("slow-true/1" "refuse-loudly/1"
              ;; this file's own edge type (GH #123)
              "rl5-link/2" "rl5-link/3"
              ;; link-tests.lisp's link classes (GH #630): unlisted,
              ;; a link goal reads as :STORE-READ, tested there
              "rtl-claim-link/2" "rtl-claim-link/3"
              "rl-knows/2" "rl-knows/3"
              "rl-known-by/2" "rl-known-by/3")
            :test #'string=)))
    (is (null unclassified)
        "functors with no entry in *STANDING-QUERY-FUNCTOR-CLASSES*: ~S"
        unclassified)))

;;; The rounds guard counts the step's own drains only (#472)

(defun commit-up-paced (g prefix n pause)
  "N \"up\" claims keyed PREFIX0.., each in its own transaction, PAUSE
seconds apart, on the calling thread.  Returns nothing."
  (let ((graph-db:*graph* g))
    (dotimes (i n)
      (with-transaction ((graph-db::transaction-manager g))
        (make-rt-claim-unary :graph g :subject-namespace :host
                             :subject-key (format nil "~A~D" prefix i)
                             :relation "up" :producer "scan-t"
                             :standing :observed))
      (sleep pause))))

(defun status (g)
  (graph-db.rules:forward-rules-status g))

(defun paced-writers-lose-nothing (g &rest enable-args)
  "#472's measurement: two threads commit faster than a 30 ms action
serves them, so the running step's queue is never empty between
drains; those drains are foreign commits, not an action feeding its
own read, so nothing is dropped at any bound.  ENABLE-ARGS go to
ENABLE-FORWARD-RULES; under :DRAIN :CALLER a drainer thread calls
FORWARD-STEP until the writers are done and the queue is empty."
  (let ((calls 0)
        (lock (bt:make-lock "paced"))
        (rounds graph-db.rules:*rules-max-rounds*)
        (caller-p (eq :caller (getf enable-args :drain))))
    ;; Set, not bound: the steps run on the writer threads.  Three
    ;; drains of a growing queue take about a dozen deltas; the
    ;; writers supply eighty, so the stream outlasts the bound.
    (setf graph-db.rules:*rules-max-rounds* 3)
    (unwind-protect
         (with-production ("paced" :version "1" :family rt-claim
                                   :body *q3-body*
                                   :action (lambda (event match)
                                             (declare (ignore match))
                                             (when (eq event :added)
                                               (bt:with-lock-held (lock)
                                                 (incf calls)))
                                             (sleep 0.03)))
           (apply #'graph-db.rules:enable-forward-rules g enable-args)
           (let* ((done nil)
                  (drainer
                    (and caller-p
                         (bt:make-thread
                          (lambda ()
                            (let ((graph-db:*graph* g))
                              (loop
                                (graph-db.rules:forward-step g)
                                (when (and done
                                           (zerop (getf (status g)
                                                        :queue-depth)))
                                  (return))
                                (sleep 0.005))))
                          :name "paced drainer")))
                  (a (bt:make-thread
                      (lambda () (commit-up-paced g "a" 40 0.01))
                      :name "paced a"))
                  (b (bt:make-thread
                      (lambda () (commit-up-paced g "b" 40 0.01))
                      :name "paced b")))
             (bt:join-thread a)
             (bt:join-thread b)
             (setf done t)
             (when drainer (bt:join-thread drainer)))
           (let ((status (graph-db.rules:forward-rules-status g)))
             (is (eql 0 (getf status :queue-depth)))
             (is (null (find :rounds (getf status :failures) :key #'car)))
             (is (= 80 calls))
             (is (= 80 (length (firings g "paced"))))))
      (setf graph-db.rules:*rules-max-rounds* rounds))))

(test foreign-commits-never-trip-the-rounds-guard
  (with-rules-graph (g)
    (paced-writers-lose-nothing g)))

(test foreign-commits-never-trip-the-rounds-guard-under-drain-caller
  "#472 under #467's mode: the same stream, drained by the caller."
  (with-rules-graph (g)
    (paced-writers-lose-nothing g :drain :caller)))

(defparameter *pong-body*
  "(claim ?p rt-claim \"host\" ?h \"pong\" nil nil) (claim-current ?p)")

(defun commit-pong-elsewhere (g)
  "One \"pong\" claim committed on a helper thread and joined: a foreign
delta queued on whatever step is running.  Returns nothing."
  (bt:join-thread
   (bt:make-thread
    (lambda ()
      (let ((graph-db:*graph* g))
        (with-transaction ((graph-db::transaction-manager g))
          (make-rt-claim-unary :graph g :subject-namespace :host
                               :subject-key "p1" :relation "pong"
                               :producer "scan-t" :standing :observed))))
    :name "pong committer")))

(defun echo-stops-and-the-foreign-pong-fires (g &rest enable-args)
  "#472's second acceptance line: the echo production is stopped at the
bound, and a foreign commit queued beside the delta the guard drops
still fires.  The pong is committed at the fifth echo, which runs the
delta of generation 4 and queues generation 5, the one the bound of 5
drops: the pong is in the queue with it, and a guard that dropped the
whole queue would lose it (review of #472; #475).  ENABLE-ARGS go to
ENABLE-FORWARD-RULES; under :DRAIN :CALLER a helper thread drains."
  (let ((echoes 0)
        (pongs '())
        (lock (bt:make-lock "echo"))
        (rounds graph-db.rules:*rules-max-rounds*)
        (caller-p (eq :caller (getf enable-args :drain))))
    ;; Set, not bound: under :caller the step runs on the drainer.
    (setf graph-db.rules:*rules-max-rounds* 5)
    (unwind-protect
         (with-production ("pong" :version "1" :family rt-claim
                                  :body *pong-body*
                                  :action (lambda (event match)
                                            (declare (ignore match))
                                            (bt:with-lock-held (lock)
                                              (push event pongs))))
           (with-production
               ("echo" :version "1" :family rt-claim :body *echo-body*
                       :writes '()
                       :action
                       (lambda (event match)
                         (declare (ignore match))
                         (when (eq event :added)
                           (let ((n (bt:with-lock-held (lock)
                                      (incf echoes))))
                             (when (= n 5) (commit-pong-elsewhere g))
                             (with-transaction
                                 ((graph-db::transaction-manager g))
                               (make-rt-claim-unary
                                :graph g :subject-namespace :host
                                :subject-key (format nil "h~D" n)
                                :relation "ping" :producer "echo"
                                :standing :inferred))))))
             (apply #'graph-db.rules:enable-forward-rules g enable-args)
             (finishes
               (with-transaction ((graph-db::transaction-manager g))
                 (make-rt-claim-unary :graph g :subject-namespace :host
                                      :subject-key "h0" :relation "ping"
                                      :producer "scan-t"
                                      :standing :observed)))
             (when caller-p (caller-drains g))
             (let ((status (status g)))
               (is (find :rounds (getf status :failures) :key #'car))
               (is (<= echoes 7))
               (is (equal '(:added) pongs))
               (is (eql 0 (getf status :queue-depth)))
               (is-false (getf status :running-p)))))
      (setf graph-db.rules:*rules-max-rounds* rounds))))

(test the-rounds-guard-drops-only-the-deltas-the-action-fed
  (with-rules-graph (g)
    (echo-stops-and-the-foreign-pong-fires g)))

(test the-rounds-guard-drops-only-the-deltas-the-action-fed-under-drain-caller
  (with-rules-graph (g)
    (echo-stops-and-the-foreign-pong-fires g :drain :caller)))

;;; :drain :caller -- the hook queues, the caller drains (#467)

(defun caller-drains (g)
  "FORWARD-STEP on a helper thread, joined: the application's drainer."
  (bt:join-thread
   (bt:make-thread (lambda ()
                     (let ((graph-db:*graph* g))
                       (graph-db.rules:forward-step g)))
                   :name "drainer")))

(test under-drain-caller-a-commit-runs-nothing-and-the-caller-delivers-in-order
  "#467: with a slow production, three commits return with no body and
no action run; FORWARD-STEP from another thread delivers the three
matches in commit order.  Actions entered are counted, not the clock
read: a busy machine is slow too (#10022)."
  (with-rules-graph (g)
    (let ((got '())
          (entered 0)
          (lock (bt:make-lock "got")))
      (with-production ("slow" :version "1" :family rt-claim
                               :body *q3-body*
                               :action (lambda (event match)
                                         (bt:with-lock-held (lock)
                                           (incf entered))
                                         (sleep 0.2)
                                         (bt:with-lock-held (lock)
                                           (push (list event match) got))))
        (graph-db.rules:enable-forward-rules g :drain :caller)
        (is (eq :caller (getf (status g) :drain)))
        (dolist (h '("h1" "h2" "h3"))
          (commit-host-claim g h "up" "scan-t"))
        (is (eql 0 (bt:with-lock-held (lock) entered)))
        (is (null got))
        (is (eql 3 (getf (status g) :queue-depth)))
        (caller-drains g)
        (is (equal '("h1" "h2" "h3")
                   (loop for (event match) in (reverse got)
                         when (eq event :added) collect (binding match "?H"))))
        (is (eql 0 (getf (status g) :queue-depth)))
        (is-true (run-rules-is-quiet g))))))

(test under-drain-caller-the-outermost-commit-drains-nothing
  "#467: %DRAIN-QUEUES skips the graph, a nested commit included."
  (with-rules-graph (g)
    (write-web-hosts g)
    (graph-db.rules:enable-forward-rules g :drain :caller)
    (with-transaction ((graph-db::transaction-manager g))
      (commit-runs-web g "h2")          ; nested: its own transaction
      (make-rt-claim-binary :graph g :subject-namespace :host
                            :subject-key "h1" :relation "runs"
                            :object-namespace :app :object-key "web"
                            :producer "scan-t" :standing :observed))
    (is (null (derived g 'rt-claim "web-hosts")))
    (is (eql 2 (getf (status g) :queue-depth)))
    (caller-drains g)
    (is (equal '("h1" "h2")
               (sort (mapcar #'claim-object-key
                             (derived g 'rt-claim "web-hosts"))
                     #'string<)))
    (is-true (run-rules-is-quiet g))))

(test on-queue-is-called-outside-every-lock-for-each-queued-delta
  "#467: a commit's delta and a threshold timer's delta each call
ON-QUEUE with the graph, outside the state's lock, and only queue."
  (with-rules-graph (g)
    (write-rule g :name "settled" :version "1" :family "rtt-claim"
                  :head *settled-head* :body *settled-body*)
    (let ((calls '())
          (lock (bt:make-lock "on-queue")))
      (graph-db.rules:enable-forward-rules
       g :drain :caller
       :on-queue (lambda (graph)
                   (let ((state (graph-db.rules::%forward-state graph)))
                     (bt:with-lock-held (lock)
                       (push (list graph
                                   (and state
                                        (lock-free-within-p
                                         (graph-db.rules::forward-state-lock
                                          state)
                                         1)))
                             calls)))))
      (commit-runs-web g "h1")
      (is (equal (list (list g t)) calls))
      (is (eql 1 (getf (status g) :queue-depth)))
      (caller-drains g)
      (is (eql 1 (getf (status g) :timers)))
      (is-true (wait-until (lambda () (bt:with-lock-held (lock)
                                        (= 2 (length calls))))
                           3))
      (is (equal (list g t) (first calls)))
      (is (null (settled-hosts g)))
      (is (eql 1 (getf (status g) :queue-depth)))
      (caller-drains g)
      (is (equal '("h1") (settled-hosts g)))
      (is-true (run-rules-is-quiet g)))))

(test under-drain-caller-the-opt-in-hold-queues-and-tells-the-caller
  "#467: a commit during the opt-in's RUN-RULES queues, ON-QUEUE hears
of it, and the opt-in drains nothing at its end."
  (with-rules-graph (g)
    (write-rule g :name "web-hosts" :version "1" :family "rt-claim"
                  :head *web-hosts-head* :body *slow-web-hosts-body*)
    (commit-runs-web g "h1")
    (setf *slow-seconds* 0.6)
    (let ((calls 0)
          (lock (bt:make-lock "hold")))
      (unwind-protect
           (let ((thread
                   (bt:make-thread
                    (lambda ()
                      (let ((graph-db:*graph* g))
                        (graph-db.rules:enable-forward-rules
                         g :drain :caller
                         :on-queue (lambda (graph)
                                     (declare (ignore graph))
                                     (bt:with-lock-held (lock)
                                       (incf calls)))))))))
             (is-true (wait-until (lambda () (getf (status g) :running-p))
                                  3))
             (commit-runs-web g "h2")
             (bt:join-thread thread)
             (is (equal '("h1")
                        (mapcar #'claim-object-key
                                (derived g 'rt-claim "web-hosts"))))
             (is (eql 1 (getf (status g) :queue-depth)))
             (is (= 1 calls))
             (setf *slow-seconds* 0)
             (caller-drains g)
             (is (equal '("h1" "h2")
                        (sort (mapcar #'claim-object-key
                                      (derived g 'rt-claim "web-hosts"))
                              #'string<))))
        (setf *slow-seconds* 0)))))

;;; :on-failure and rule-report-condition (#468)

(defvar *heard* '()
  "What an :ON-FAILURE function heard, newest first:
(name tag text condition-type in-transaction-p).")

(defun hear-failure (name tag text condition)
  (push (list name tag text (type-of condition)
              (and graph-db::*transaction* t))
        *heard*))

(defun heard (&optional tag)
  (loop for h in (reverse *heard*)
        when (or (null tag) (eq tag (second h))) collect h))

(defparameter *unbounded-up-body*
  "(claim ?p rt-claim ?ns ?k \"up\" nil nil) (claim-current ?p)"
  "A body whose claim/7 goal walks the family: refused at run as
cost-unbounded, which is a :BUDGET report with its own condition.")

(test on-failure-hears-a-compile-refusal-and-a-bodys-refusal
  "#468: a production that stops compiling and a rule body that refuses
each reach FN once, with the report's tag and the caught condition,
outside any transaction."
  (with-rules-graph (g)
    (let ((*heard* '()))
      (graph-db.rules:enable-forward-rules g :on-failure #'hear-failure)
      ;; Both after the opt-in, so each refuses once, at the commit.
      (write-rule g :name "web-hosts" :version "1" :family "rt-claim"
                    :head *web-hosts-head* :body *refusing-web-hosts-body*)
      (with-production ("loop" :version "1" :family rt-claim
                               :body *self-feeding-body*
                               :writes '("hosted-on")
                               :action (note-firing "loop"))
        (commit-runs-web g "h1")
        (let ((compile (heard :rule)))
          (is (find "loop" compile :key #'first :test #'equal))
          (is (find "web-hosts" compile :key #'first :test #'equal))
          (is (equal '(graph-db.rules:rule-compile-error)
                     (mapcar #'fourth
                             (remove "loop" compile :key #'first
                                                    :test-not #'equal))))
          (is (equal '(graph-db.rules::rule-run-refusal)
                     (mapcar #'fourth
                             (remove "web-hosts" compile :key #'first
                                                         :test-not #'equal))))
          (is (every #'null (mapcar #'fifth *heard*)))
          (is (= (length *heard*)
                 (length (getf (status g) :failures)))))))))

(test on-failure-hears-an-actions-error-and-the-rounds-guard
  (with-rules-graph (g)
    (let ((*heard* '())
          (*fired* '())
          (graph-db.rules:*rules-max-rounds* 3))
      (with-production ("boom" :version "1" :family rt-claim
                               :body *q3-body*
                               :action (lambda (event match)
                                         (declare (ignore event match))
                                         (error "boom")))
        (with-production
            ("echo" :version "1" :family rt-claim :body *echo-body*
                    :writes '()
                    :action (lambda (event match)
                              (when (eq event :added)
                                (push (list "echo" event (getf match :key))
                                      *fired*)
                                (with-transaction
                                    ((graph-db::transaction-manager g))
                                  (make-rt-claim-unary
                                   :graph g :subject-namespace :host
                                   :subject-key (format nil "h~D"
                                                        (length *fired*))
                                   :relation "ping" :producer "echo"
                                   :standing :inferred)))))
          (graph-db.rules:enable-forward-rules g :on-failure #'hear-failure)
          (commit-host-claim g "h1" "up" "scan-t")
          (is (equal '(("boom" :action simple-error))
                     (mapcar (lambda (h) (list (first h) (second h)
                                               (fourth h)))
                             (heard :action))))
          (commit-host-claim g "h0" "ping" "scan-t")
          (is (= 1 (length (heard :rounds))))
          (is (eq 'null (fourth (first (heard :rounds)))))
          (is (every #'null (mapcar #'fifth *heard*)))
          (is (= (length *heard*)
                 (length (getf (status g) :failures)))))))))

(test on-failure-hears-an-escape-from-the-step
  (with-rules-graph (g)
    (let ((*heard* '()))
      (with-production ("web-watch" :version "1" :family rt-claim
                                    :body *web-watch-body*
                                    :action (note-firing "web-watch"))
        (graph-db.rules:enable-forward-rules g :on-failure #'hear-failure)
        (let ((original (fdefinition 'graph-db.rules:run-forward-strata)))
          (unwind-protect
               (progn
                 (setf (fdefinition 'graph-db.rules:run-forward-strata)
                       (lambda (&rest args)
                         (declare (ignore args))
                         (error "escaped")))
                 (commit-runs-web g "h1")
                 (is (equal '((:step :step simple-error nil))
                            (mapcar (lambda (h) (list (first h) (second h)
                                                      (fourth h) (fifth h)))
                                    (heard :step))))
                 (is (search "escaped" (third (first (heard :step))))))
            (setf (fdefinition 'graph-db.rules:run-forward-strata)
                  original)))))))

(test on-failure-hears-the-opt-ins-own-refusals
  "#468: a production over budget at the opt-in lands on :FAILURES and
reaches FN, and a cost-unbounded goal is told from a budget overrun by
its condition."
  (with-rules-graph (g)
    (let ((*heard* '()))
      (commit-host-claim g "h1" "up" "scan-t")
      (with-production ("unbounded" :version "1" :family rt-claim
                                    :body *unbounded-up-body*
                                    :action (note-firing "unbounded"))
        (graph-db.rules:enable-forward-rules g :on-failure #'hear-failure)
        (is (equal '(("unbounded" :budget
                      graph-db::prolog-cost-unbounded-error nil))
                   (mapcar (lambda (h) (list (first h) (second h)
                                             (fourth h) (fifth h)))
                           (heard))))
        (is (equal '("unbounded")
                   (mapcar #'car (getf (status g) :failures))))))))

(test a-signal-from-on-failure-is-logged-and-the-step-goes-on
  (with-rules-graph (g)
    (let ((*fired* '()))
      (with-production ("boom" :version "1" :family rt-claim
                               :body *q3-body*
                               :action (lambda (event match)
                                         (declare (ignore event match))
                                         (error "boom")))
        (with-production ("web-watch" :version "1" :family rt-claim
                                      :body *web-watch-body*
                                      :action (note-firing "web-watch"))
          (graph-db.rules:enable-forward-rules
           g :on-failure (lambda (&rest args)
                           (declare (ignore args))
                           (error "the listener broke")))
          (finishes (commit-host-claim g "h1" "up" "scan-t"))
          (finishes (commit-runs-web g "h1"))
          (is (equal '(:added) (mapcar #'second (fired))))
          (is (find "boom" (getf (status g) :failures)
                    :key #'car :test #'equal))
          (is (eql 0 (getf (status g) :queue-depth))))))))

(test deleting-a-stored-production-from-on-failure-stops-it-firing
  "#468: FN runs outside the step's transactions, so it may delete the
record whose action failed; the production fires no more and the step
stays sound."
  (with-rules-graph (g)
    (let ((calls 0))
      (setf (gethash "fragile-action" graph-db.rules:*production-actions*)
            (lambda (event match)
              (declare (ignore event match))
              (incf calls)
              (error "fragile")))
      (unwind-protect
           (progn
             (with-transaction ((graph-db::transaction-manager g))
               (graph-db.rules:make-production
                :graph g :name "fragile" :version "1" :family "rt-claim"
                :body *q3-body* :salience 0 :writes '()
                :action "fragile-action"))
             (graph-db.rules:enable-forward-rules
              g :on-failure (lambda (name tag text condition)
                              (declare (ignore tag text condition))
                              (when (equal name "fragile")
                                (with-transaction
                                    ((graph-db::transaction-manager g))
                                  (mark-deleted
                                   (graph-db.rules:find-production
                                    g "fragile"))))))
             (commit-host-claim g "h1" "up" "scan-t")
             (is (= 1 calls))
             (is (null (graph-db.rules:find-production g "fragile")))
             (commit-host-claim g "h2" "up" "scan-t")
             (is (= 1 calls))
             (is (eql 0 (getf (status g) :queue-depth)))
             (is-true (run-rules-is-quiet g)))
        (remhash "fragile-action" graph-db.rules:*production-actions*)))))

(test rule-report-condition-carries-the-caught-condition
  "#468: RUN-RULE's report keeps the condition behind its refusal, so a
consumer seeding one production with RUN-RULE reads a refusal the same
way FN does."
  (with-rules-graph (g)
    (commit-runs-web g "h1")
    (let ((r (graph-db.rules:run-rule
              g (spec :name "loud" :version "1" :family "rt-claim"
                      :head *web-hosts-head*
                      :body *refusing-web-hosts-body*))))
      (is (eq :refused (graph-db.rules:rule-report-outcome r)))
      (is (typep (graph-db.rules:rule-report-condition r)
                 'graph-db.rules::rule-run-refusal)))
    (let ((r (graph-db.rules:run-rule
              g (spec :name "unbounded" :version "1" :family "rt-claim"
                      :head *flag-from-up-head* :body *unbounded-up-body*))))
      (is (equal '(:budget) (mapcar #'car (graph-db.rules:rule-report-refusals
                                           r))))
      (is (typep (graph-db.rules:rule-report-condition r)
                 'graph-db::prolog-cost-unbounded-error)))
    (let ((r (graph-db.rules:run-rule
              g (spec :name "ok" :version "1" :family "rt-claim"
                      :head *web-hosts-head* :body *web-hosts-body*))))
      (is (null (graph-db.rules:rule-report-condition r))))))

;;; :on-step, a step's reports as they happen (#561)

(defvar *step-heard* '()
  "What an :ON-STEP function heard, newest first: (graph reports).")

(defun hear-step (graph reports)
  (push (list graph reports) *step-heard*))

(defun step-calls ()
  "The (graph reports) an :ON-STEP function heard, oldest first."
  (reverse *step-heard*))

(defun report-of (rule-name reports)
  "REPORTS' report for RULE-NAME, or NIL."
  (find rule-name reports
        :key #'graph-db.rules:rule-report-rule-name :test #'string=))

(test on-step-hears-a-steps-reports
  "#561: one commit of a premise a rule reads calls ON-STEP once,
outside the step's transaction, with the graph and the rule's
:DERIVED report."
  (with-rules-graph (g)
    (let ((*step-heard* '()))
      (write-rule g :name "web-hosts" :version "1" :family "rt-claim"
                    :head *web-hosts-head* :body *web-hosts-body*)
      (graph-db.rules:enable-forward-rules g :on-step #'hear-step)
      (setf *step-heard* '())
      (commit-runs-web g "h1")
      (let ((calls (step-calls)))
        (is (= 1 (length calls)))
        (when calls
          (is (eq g (first (first calls))))
          (let ((r (report-of "web-hosts" (second (first calls)))))
            (is (not (null r)))
            (when r
              (is (eq :derived
                      (graph-db.rules:rule-report-outcome r)))
              (is (<= 1 (graph-db.rules:rule-report-derived r))))))))))

(test on-step-hears-a-refused-report
  "#561: a rule body's refusal reaches ON-STEP as a :REFUSED report
with its refusals, and ON-FAILURE given too still hears it."
  (with-rules-graph (g)
    (let ((*step-heard* '())
          (*heard* '()))
      (graph-db.rules:enable-forward-rules
       g :on-step #'hear-step :on-failure #'hear-failure)
      (write-rule g :name "web-hosts" :version "1" :family "rt-claim"
                    :head *web-hosts-head* :body *refusing-web-hosts-body*)
      (setf *step-heard* '() *heard* '())
      (commit-runs-web g "h1")
      (let ((calls (step-calls)))
        (is (= 1 (length calls)))
        (when calls
          (let ((r (report-of "web-hosts" (second (first calls)))))
            (is (not (null r)))
            (when r
              (is (eq :refused
                      (graph-db.rules:rule-report-outcome r)))
              (is (member :rule
                          (mapcar #'car
                                  (graph-db.rules:rule-report-refusals r))))))))
      (is (find "web-hosts" (getf (status g) :failures)
                :key #'car :test #'equal))
      (is (find "web-hosts" (heard :rule) :key #'first :test #'equal)))))

(test on-step-that-signals-breaks-nothing
  "#561: a signal from ON-STEP is logged and the step goes on: the
committing WITH-TRANSACTION returns, the conclusion is derived,
nothing lands on :FAILURES, and the next step calls it again."
  (with-rules-graph (g)
    (let ((calls 0))
      (graph-db.rules:enable-forward-rules
       g :on-step (lambda (graph reports)
                    (declare (ignore graph reports))
                    (incf calls)
                    (error "the listener broke")))
      (write-rule g :name "web-hosts" :version "1" :family "rt-claim"
                    :head *web-hosts-head* :body *web-hosts-body*)
      (finishes (commit-runs-web g "h1"))
      (is (= 1 calls))
      (is (= 1 (length (derived g 'rt-claim "web-hosts"))))
      (is (null (getf (status g) :failures)))
      (finishes (commit-runs-web g "h2"))
      (is (= 2 calls))
      (is (= 2 (length (derived g 'rt-claim "web-hosts")))))))

(test on-step-is-not-called-when-no-rule-ran
  "#561: a commit that no rule reads from calls ON-STEP not at all."
  (with-rules-graph (g)
    (let ((*step-heard* '()))
      (graph-db.rules:enable-forward-rules g :on-step #'hear-step)
      (write-rule g :name "web-hosts" :version "1" :family "rt-claim"
                    :head *web-hosts-head* :body *web-hosts-body*)
      (setf *step-heard* '())
      (commit-host-claim g "h9" "up" "scan-t")
      (is (null (step-calls))))))

(test on-step-hears-the-opt-ins-own-run
  "#561: a premise committed before the opt-in is heard once, by the
opt-in's own RUN-RULES, with the rule's :DERIVED report."
  (with-rules-graph (g)
    (let ((*step-heard* '()))
      (write-rule g :name "web-hosts" :version "1" :family "rt-claim"
                    :head *web-hosts-head* :body *web-hosts-body*)
      (commit-runs-web g "h1")
      (graph-db.rules:enable-forward-rules g :on-step #'hear-step)
      (let ((calls (step-calls)))
        (is (= 1 (length calls)))
        (when calls
          (is (eq g (first (first calls))))
          (let ((r (report-of "web-hosts" (second (first calls)))))
            (is (not (null r)))
            (when r
              (is (eq :derived
                      (graph-db.rules:rule-report-outcome r)))
              (is (<= 1 (graph-db.rules:rule-report-derived r))))))))))

(test on-step-runs-on-the-callers-thread-when-the-caller-drains
  "#561: under :DRAIN :CALLER a commit queues and calls nothing; the
FORWARD-STEP thread hears the step, on that thread."
  (with-rules-graph (g)
    (let ((threads '()))
      (graph-db.rules:enable-forward-rules
       g :drain :caller
       :on-step (lambda (graph reports)
                  (declare (ignore graph reports))
                  (push (bt:current-thread) threads)))
      (write-rule g :name "web-hosts" :version "1" :family "rt-claim"
                    :head *web-hosts-head* :body *web-hosts-body*)
      (commit-runs-web g "h1")
      (is (null threads))
      (is (eql 1 (getf (status g) :queue-depth)))
      (let ((thread (bt:make-thread
                     (lambda () (graph-db.rules:forward-step g))
                     :name "drainer")))
        (bt:join-thread thread)
        (is (eql thread (first threads)))))))

(test enabling-again-replaces-on-step
  "#561: enabling again replaces ON-STEP and NIL removes it: only the
replacement hears the next step."
  (with-rules-graph (g)
    (let ((*step-heard* '())
          (second-heard '()))
      (write-rule g :name "web-hosts" :version "1" :family "rt-claim"
                    :head *web-hosts-head* :body *web-hosts-body*)
      (graph-db.rules:enable-forward-rules g :on-step #'hear-step)
      (setf *step-heard* '())
      (commit-runs-web g "h1")
      (is (= 1 (length (step-calls))))
      (setf *step-heard* '())
      (graph-db.rules:enable-forward-rules
       g :on-step (lambda (graph reports)
                    (declare (ignore graph reports))
                    (push t second-heard)))
      (setf *step-heard* '() second-heard '())
      (commit-runs-web g "h2")
      (is (null (step-calls)))
      (is (equal '(t) second-heard))
      (setf second-heard '())
      (graph-db.rules:enable-forward-rules g)
      (setf *step-heard* '() second-heard '())
      (commit-runs-web g "h3")
      (is (null (step-calls)))
      (is (null second-heard)))))

;;; One recompile parses each rule's text once (#474)

(test one-recompile-parses-each-rules-text-once
  "#474: twenty productions recompiled after the cache stamp is cleared
guard each text a bounded number of times -- once for the rule and once
for its edges -- not once per other rule."
  (with-rules-graph (g)
    (let ((names (loop for i below 20 collect (format nil "p~2,'0d" i))))
      (unwind-protect
           (progn
             (dolist (n names)
               (graph-db.rules:def-production n :version "1"
                 :family rt-claim
                 :body (format nil "(claim ?p rt-claim \"host\" ?h ~S nil nil)"
                               n)
                 :action (lambda (e m) (list e m))))
             (graph-db.rules:enable-forward-rules g)
             (let ((state (graph-db.rules::%forward-state g))
                   (calls 0)
                   (original (fdefinition 'graph-db.query:guard-query-text)))
               (setf (graph-db.rules::forward-state-cache-stamp state) nil)
               (unwind-protect
                    (progn
                      (setf (fdefinition 'graph-db.query:guard-query-text)
                            (lambda (&rest args)
                              (incf calls)
                              (apply original args)))
                      (graph-db.rules::%forward-compiled g state))
                 (setf (fdefinition 'graph-db.query:guard-query-text)
                       original))
               (is (= 20 (length (graph-db.rules::forward-state-compiled
                                  state))))
               (is (<= calls 60) "~D guard calls for 20 rules" calls)))
        (dolist (n names) (graph-db.rules:undef-production n))))))

;;; A production's write read by a rule is an order, not a cycle (#469
;;; follow-up, found by #475's test)

(defparameter *from-audit-head*
  "(claim ?c rt-claim \"host\" ?k \"audited\" nil nil)")
(defparameter *from-audit-body*
  "(claim ?p rt-claim \"host\" ?k \"audit\" nil nil)")
(defparameter *up-from-x-head*
  "(claim ?c rt-claim \"host\" ?k \"up\" nil nil)")
(defparameter *up-from-x-body*
  "(claim ?p rt-claim \"host\" ?k \"x\" nil nil)")

(test a-write-a-rule-reads-orders-the-rule-after-and-is-no-cycle
  "A production writing audit beside a rule deriving from audit
compiles; one writing x beside a rule deriving the production's own
read up from x is the cycle."
  (with-rules-graph (g)
    (unwind-protect
         (progn
           (graph-db.rules:def-rule "from-audit" :version "1"
             :family rt-claim :head *from-audit-head*
             :body *from-audit-body*)
           (graph-db.rules:def-rule "up-from-x" :version "1"
             :family rt-claim :head *up-from-x-head* :body *up-from-x-body*)
           (is (null (production-refusal g "writes-audit" *q3-body*
                                         :writes '("audit"))))
           (is (search "cycle" (production-refusal g "writes-x" *q3-body*
                                                   :writes '("x")))))
      (graph-db.rules:undef-rule "from-audit")
      (graph-db.rules:undef-rule "up-from-x"))))

;;; The rounds guard counts a chain of deltas, not drains (#475)

(defparameter *audited-head*
  "(claim ?c rt-claim \"host\" ?k \"audited\" nil nil)")
(defparameter *audited-body*
  "(claim ?p rt-claim \"host\" ?k \"audit\" nil nil) (claim-current ?p)")

(test an-action-that-writes-on-every-match-never-trips-the-rounds-guard
  "#475: under a steady foreign stream an action that writes an audit
claim nothing feeds back is not an action feeding its own read, so at
any bound nothing is dropped, and a rule reading audit derives for
every match."
  (with-rules-graph (g)
    (let ((rounds graph-db.rules:*rules-max-rounds*))
      (setf graph-db.rules:*rules-max-rounds* 5)
      (unwind-protect
           (progn
             (graph-db.rules:def-rule "audited" :version "1"
               :family rt-claim :head *audited-head* :body *audited-body*)
             (with-production
                 ("auditor" :version "1" :family rt-claim :body *q3-body*
                            :writes '("audit")
                            :action
                            (lambda (event match)
                              (when (eq event :added)
                                (with-transaction
                                    ((graph-db::transaction-manager g))
                                  (make-rt-claim-unary
                                   :graph g :subject-namespace :host
                                   :subject-key (binding match "?H")
                                   :relation "audit" :producer "auditor"
                                   :standing :inferred)))))
               (graph-db.rules:enable-forward-rules g :drain :caller)
               (let* ((done nil)
                      (drainer
                        (bt:make-thread
                         (lambda ()
                           (let ((graph-db:*graph* g))
                             (loop
                               (graph-db.rules:forward-step g)
                               (when (and done
                                          (zerop (getf (status g)
                                                       :queue-depth)))
                                 (return))
                               (sleep 0.005))))
                         :name "audit drainer"))
                      (a (bt:make-thread
                          (lambda () (commit-up-paced g "a" 40 0.01))
                          :name "audit a"))
                      (b (bt:make-thread
                          (lambda () (commit-up-paced g "b" 40 0.01))
                          :name "audit b")))
                 (bt:join-thread a)
                 (bt:join-thread b)
                 (setf done t)
                 (bt:join-thread drainer))
               (let ((status (status g)))
                 (is (null (find :rounds (getf status :failures)
                                 :key #'car)))
                 (is (= 80 (length (firings g "auditor"))))
                 (is (= 80 (length (derived g 'rt-claim "audited"))))
                 (is-true (run-rules-is-quiet g)))))
        (graph-db.rules:undef-rule "audited")
        (setf graph-db.rules:*rules-max-rounds* rounds)))))

;;; The per-identity resolver (#457, spec
;;; docs/superpowers/specs/2026-11-05-forward-step-reads-design.md §2)

(defun flagged-rule-and-compiled (g n)
  "The \"flagged\" rule written, N \"up\" premises and the strict mode
committed, the rule run once.  => (VALUES RECORD COMPILED)."
  (let ((r (write-rule g :name "flagged" :version "1" :family "rt-claim"
                       :head *flagged-head* :body *flagged-body*)))
    (seed-keys g n :relation "up")
    (with-transaction ((graph-db::transaction-manager g))
      (make-rt-claim-binary :graph g :subject-namespace :sys
                            :subject-key "s" :relation "mode"
                            :object-namespace :val :object-key "strict"
                            :producer "ops" :standing :asserted))
    (graph-db.rules:run-rule g r)
    (values r (graph-db.rules:compile-rule g r))))

(test claim-by-dedupe-key-resolves-a-derived-claim-retracted-or-not
  "Spec §2: a dedupe key resolves the producer's claim under it through
the subject-relation index, retracted as well as current, and NIL for
an identity nothing has."
  (with-rules-graph (g)
    (multiple-value-bind (r compiled) (flagged-rule-and-compiled g 3)
      (declare (ignore r))
      (let* ((family (graph-db.rules::compiled-rule-family compiled))
             (c (find "k00" (derived g 'rt-claim "flagged")
                      :key #'claim-subject-key :test #'string=))
             (key (graph-db.rules::%existing-key c family)))
        (is (equal '(:host "k00" "flagged" nil nil nil) key))
        (is (equalp (graph-db:id c)
                    (graph-db:id (graph-db.rules::%claim-by-dedupe-key
                                  g compiled key))))
        (retract-claim c)
        (let ((again (graph-db.rules::%claim-by-dedupe-key g compiled key)))
          (is (equalp (graph-db:id c) (graph-db:id again)))
          (is-false (claim-current-p again)))
        (is (null (graph-db.rules::%claim-by-dedupe-key
                   g compiled '(:host "nobody" "flagged" nil nil nil))))
        ;; Another producer's claim under the same endpoints is not it.
        (with-transaction ((graph-db::transaction-manager g))
          (make-rt-claim-unary :graph g :subject-namespace :host
                               :subject-key "k01" :relation "flagged"
                               :producer "hand" :standing :asserted))
        (let ((k01 (graph-db.rules::%claim-by-dedupe-key
                    g compiled '(:host "k01" "flagged" nil nil nil))))
          (is (string= "rule/flagged" (claim-producer k01))))))))

(test claim-by-dedupe-key-matches-a-temporal-claim-by-its-extent-start
  "Review Focus 1: a temporal family's dedupe key carries the extent
start, so two derived claims of one endpoint pair resolve apart."
  (with-rules-graph (g)
    (seed g)
    (seed-temporal g)
    (let* ((r (write-host-version g))
           (compiled (progn (graph-db.rules:run-rule g r :history t)
                            (graph-db.rules:compile-rule g r)))
           (family (graph-db.rules::compiled-rule-family compiled))
           (h1-v2 (remove-if-not
                   (lambda (c) (and (string= "h1" (claim-subject-key c))
                                    (string= "2" (claim-object-key c))))
                   (derived g 'rtt-claim "host-version"))))
      (is (= 2 (length h1-v2)))
      (dolist (c h1-v2)
        (let ((found (graph-db.rules::%claim-by-dedupe-key
                      g compiled (graph-db.rules::%existing-key c family))))
          (is (equalp (graph-db:id c) (graph-db:id found))))))))

(test a-lazy-existing-resolves-on-demand-and-caches-the-miss
  "Spec §2: the forward path's resolver starts empty, resolves a key
when asked and remembers the answer, a miss included; the full path's
is seeded and never resolves."
  (with-rules-graph (g)
    (multiple-value-bind (r compiled) (flagged-rule-and-compiled g 2)
      (declare (ignore r))
      (let ((lazy (graph-db.rules::%lazy-existing g compiled))
            (seeded (graph-db.rules::%seeded-existing g compiled))
            (hit '(:host "k00" "flagged" nil nil nil))
            (miss '(:host "nobody" "flagged" nil nil nil)))
        (is-true (graph-db.rules::%existing-lazy-p lazy))
        (is (zerop (hash-table-count (graph-db.rules::%existing-table lazy))))
        (is (string= "k00" (claim-subject-key
                            (graph-db.rules::%existing-claim lazy hit))))
        (is (null (graph-db.rules::%existing-claim lazy miss)))
        (is (= 2 (hash-table-count (graph-db.rules::%existing-table lazy))))
        (is-true (nth-value 1 (gethash miss
                                      (graph-db.rules::%existing-table
                                       lazy))))
        (is-false (graph-db.rules::%existing-lazy-p seeded))
        (is (= 2 (hash-table-count
                  (graph-db.rules::%existing-table seeded))))
        (is (null (graph-db.rules::%existing-claim seeded miss)))
        (is (= 2 (hash-table-count
                  (graph-db.rules::%existing-table seeded))))))))

;;; The reconcile walks the step's keys (#457 spec §3)

(defmacro with-counted-producer-reads ((counts) &body body)
  "BODY with CLAIMS-BY-PRODUCER counted into COUNTS, an EQUAL hash of
claim-class symbol -> calls; the original restored on exit."
  (let ((orig (gensym "ORIG")))
    `(let ((,counts (make-hash-table :test 'equal))
           (,orig (fdefinition 'graph-db.spacetime:claims-by-producer)))
       (unwind-protect
            (progn
              (setf (fdefinition 'graph-db.spacetime:claims-by-producer)
                    (lambda (graph claim-class producer &rest keys)
                      (incf (gethash claim-class ,counts 0))
                      (apply ,orig graph claim-class producer keys)))
              ,@body)
         (setf (fdefinition 'graph-db.spacetime:claims-by-producer)
               ,orig)))))

(defun commit-strict-mode (g)
  "The strict mode claim, in its own transaction.  Returns it."
  (with-transaction ((graph-db::transaction-manager g))
    (make-rt-claim-binary :graph g :subject-namespace :sys
                          :subject-key "s" :relation "mode"
                          :object-namespace :val :object-key "strict"
                          :producer "ops" :standing :asserted)))

(test a-forward-step-never-enumerates-the-producers-claims
  "Spec §3, the mutation gate for the claim reads: a one-claim commit's
forward step and a one-claim retraction's targeted step read the
touched rule's producer through CLAIMS-BY-PRODUCER zero times, and
derive and sweep exactly what they did before."
  (with-rules-graph (g)
    (write-rule g :name "flagged" :version "1" :family "rt-claim"
                  :head *flagged-head* :body *flagged-body*)
    (graph-db.rules:enable-forward-rules g)
    (seed-keys g 50 :relation "up")
    ;; DERIVED itself reads the producer, so it stays outside the
    ;; counted windows.
    (let ((mode nil))
      (with-counted-producer-reads (counts)
        (setf mode (commit-strict-mode g))
        (is (eql 0 (gethash 'rt-claim counts 0))))
      (is (= 50 (length (derived g 'rt-claim "flagged"))))
      (with-counted-producer-reads (counts)
        (retract-claim mode)
        (is (eql 0 (gethash 'rt-claim counts 0))))
      (is (null (derived g 'rt-claim "flagged")))
      (is (= 50 (length (derived g 'rt-claim "flagged" :current nil)))))
    (is-true (run-rules-is-quiet g))))

(test the-per-key-reconcile-constructs-a-desired-key-that-stands-nowhere
  "Spec §3 item 1: the targeted path has no round pass, so the per-key
reconcile constructs a desired identity no claim has, counts it
DERIVED and notes it in the resolver."
  (with-rules-graph (g)
    (multiple-value-bind (r compiled) (flagged-rule-and-compiled g 1)
      (declare (ignore r))
      (let ((desired (make-hash-table :test 'equal))
            (key '(:host "zz" "flagged" nil nil nil))
            (report (graph-db.rules::%make-rule-report
                     :rule-name "flagged" :version "1"))
            (existing (graph-db.rules::%lazy-existing g compiled)))
        (setf (gethash key desired)
              (cons (list :subject-namespace :host :subject-key "zz"
                          :extent nil)
                    '()))
        (with-transaction ((graph-db::transaction-manager g))
          (multiple-value-bind (standing swept)
              (graph-db.rules::%reconcile-claims
               compiled g report desired (list key)
               :sweep-keys (make-hash-table :test 'equal)
               :existing existing)
            (is (= 1 (length standing)))
            (is (null swept))
            (is (string= "zz" (claim-subject-key (cdr (first standing)))))
            (is (eq (cdr (first standing))
                    (graph-db.rules::%existing-claim existing key)))))
        (is (= 1 (graph-db.rules:rule-report-derived report)))
        (is (= 0 (graph-db.rules:rule-report-kept report)))
        (is (= 2 (length (derived g 'rt-claim "flagged"))))))))

;;; Provenance per touched claim (#457 spec §3)

(test a-forward-step-never-enumerates-the-producers-derivation-records
  "Spec §3, the mutation gate for the provenance reads: neither the
forward step nor the targeted step reads the producer's DERIVATION
records through CLAIMS-BY-PRODUCER, and provenance is whole."
  (with-rules-graph (g)
    (write-rule g :name "flagged" :version "1" :family "rt-claim"
                  :head *flagged-head* :body *flagged-body*)
    (graph-db.rules:enable-forward-rules g)
    (seed-keys g 5 :relation "up")
    (let ((mode nil))
      (with-counted-producer-reads (counts)
        (setf mode (commit-strict-mode g))
        (is (eql 0 (gethash 'graph-db.rules:derivation counts 0))))
      (let ((c (first (derived g 'rt-claim "flagged"))))
        (is (= 2 (length (graph-db.rules:premises-of g c))))
        (is (find "mode" (graph-db.rules:premises-of g c)
                  :key #'claim-relation :test #'string=)))
      (with-counted-producer-reads (counts)
        (retract-claim mode)
        (is (eql 0 (gethash 'graph-db.rules:derivation counts 0))))
      (is (null (derived g 'rt-claim "flagged")))
      (let ((c (first (derived g 'rt-claim "flagged" :current nil))))
        ;; D4: the records are retracted with the claim, not deleted.
        (is (= 2 (length (graph-db.rules:premises-of g c))))
        (is (every (lambda (r) (not (claim-current-p r)))
                   (claims-touching g 'graph-db.rules:derivation :claim
                                    (claim-identity-key c)
                                    :role :subject)))))
    (is-true (run-rules-is-quiet g))))

(test a-swept-claims-foreign-record-under-the-producer-is-retracted
  "Review Focus 2: a DERIVATION record under the rule's producer that is
not DERIVED-FROM, on a derived claim the targeted step sweeps, is
retracted with it, as the enumerating pass retracted it."
  (with-rules-graph (g)
    (write-rule g :name "flagged" :version "1" :family "rt-claim"
                  :head *flagged-head* :body *flagged-body*)
    (graph-db.rules:enable-forward-rules g)
    (seed-keys g 2 :relation "up")
    (let* ((mode (commit-strict-mode g))
           (c (first (derived g 'rt-claim "flagged")))
           (key (claim-identity-key c)))
      (with-transaction ((graph-db::transaction-manager g))
        (graph-db.rules::make-derivation-binary
         :graph g :subject-namespace :claim :subject-key key
         :relation "annotates" :object-namespace :claim :object-key "x"
         :producer "rule/flagged" :rule-version "1" :standing :inferred))
      (flet ((foreign ()
               (claims-touching g 'graph-db.rules:derivation :claim key
                                :role :subject :relation "annotates")))
        (is (= 1 (length (foreign))))
        (is-true (claim-current-p (first (foreign))))
        (retract-claim mode)
        (is (null (derived g 'rt-claim "flagged")))
        (is (= 1 (length (foreign))))
        (is-false (claim-current-p (first (foreign))))))))

;;; The step's cost on the status (#457 spec §4)

(test the-status-reports-the-last-steps-elapsed-time
  "Spec §4: :LAST-STEP-ELAPSED is NIL until a step has run, then the
wall seconds of the last drain."
  (with-rules-graph (g)
    (write-rule g :name "flagged" :version "1" :family "rt-claim"
                  :head *flagged-head* :body *flagged-body*)
    (graph-db.rules:enable-forward-rules g)
    (is (null (getf (graph-db.rules:forward-rules-status g)
                    :last-step-elapsed)))
    (seed-keys g 2 :relation "up")
    (let ((elapsed (getf (graph-db.rules:forward-rules-status g)
                         :last-step-elapsed)))
      (is (realp elapsed))
      (is (and (realp elapsed) (>= elapsed 0))))))

(test a-round-never-writes-the-seeded-resolver
  "Review finding 1: %ROUND-DELTA notes what it kept or constructed in a
lazy resolver only.  A seeded one is built once outside a cross-store
round's retried transaction, so a note there would hand the retry the
unwound attempt's unsaved claim as standing."
  (with-rules-graph (g)
    (multiple-value-bind (r compiled) (flagged-rule-and-compiled g 1)
      (declare (ignore r))
      (let ((desired (make-hash-table :test 'equal))
            (key '(:host "zz" "flagged" nil nil nil))
            (seeded (graph-db.rules::%seeded-existing g compiled))
            (lazy (graph-db.rules::%lazy-existing g compiled)))
        (setf (gethash key desired)
              (cons (list :subject-namespace :host :subject-key "zz"
                          :extent nil)
                    '()))
        (with-transaction ((graph-db::transaction-manager g))
          (multiple-value-bind (new count)
              (graph-db.rules::%round-delta compiled g desired seeded
                                            (list key))
            (is (= 1 count))
            (is (= 1 (length new)))
            (is-false (nth-value 1 (gethash key (graph-db.rules::%existing-table
                                                 seeded)))))
          (multiple-value-bind (new count)
              (graph-db.rules::%round-delta compiled g desired lazy
                                            (list key))
            (declare (ignore new))
            ;; The lazy one resolves the claim the first call wrote
            ;; (the overlay) and notes it; nothing is constructed twice.
            (is (= 0 count))
            (is-true (nth-value 1 (gethash key (graph-db.rules::%existing-table
                                                lazy))))))))))

(test a-commit-during-the-opt-in-queues-and-is-drained-after-it
  (with-rules-graph (g)
    (write-rule g :name "web-hosts" :version "1" :family "rt-claim"
                  :head *web-hosts-head* :body *slow-web-hosts-body*)
    (commit-runs-web g "h1")
    (setf *slow-seconds* 0.6)
    (unwind-protect
         (let ((thread (bt:make-thread
                        (lambda ()
                          (let ((graph-db:*graph* g))
                            (graph-db.rules:enable-forward-rules g))))))
           (is-true (wait-until
                     (lambda ()
                       (getf (graph-db.rules:forward-rules-status g)
                             :running-p))
                     3))
           (commit-runs-web g "h2")
           (bt:join-thread thread)
           (is (equal '("h1" "h2")
                      (sort (mapcar #'claim-object-key
                                    (derived g 'rt-claim "web-hosts"))
                            #'string<)))
           (is (zerop (getf (graph-db.rules:forward-rules-status g)
                            :queue-depth))))
      (setf *slow-seconds* 0))))

(defvar *late-events-464* nil)

(defun late-action-464 (event match)
  (declare (ignore event match))
  (push :first *late-events-464*))

(test a-rule-that-does-not-compile-is-noted-once-per-refresh-under-the-cap
  (with-rules-graph (g)
    (write-web-hosts g)
    (graph-db.rules:enable-forward-rules g)
    (unwind-protect
         (progn
           (graph-db.rules:def-rule "bad-464" :version "1" :family rt-claim
             :head *web-hosts-head*
             :body (concatenate 'string *web-hosts-body*
                                " (no-such-functor ?p)"))
           (commit-runs-web g "h1")
           (is (find "bad-464"
                     (getf (graph-db.rules:forward-rules-status g) :failures)
                     :key #'car :test #'equal))
           (let ((graph-db.rules::*forward-failures-kept* 2))
             (loop for host in '("h2" "h3")
                   do (setf (graph-db.rules::forward-state-cache-stamp
                             (graph-db.rules::%forward-state g)) nil)
                      (commit-runs-web g host))
             (is (<= (length (getf (graph-db.rules:forward-rules-status g)
                                   :failures))
                     2))))
      (graph-db.rules:undef-rule "bad-464"))))

(test a-production-action-given-as-a-symbol-is-looked-up-at-fire-time
  (with-rules-graph (g)
    (let ((*late-events-464* nil)
          (original (fdefinition 'late-action-464)))
      (unwind-protect
           (with-production ("late-464" :version "1" :family rt-claim
                                         :body *web-watch-body*
                                         :action 'late-action-464)
             (graph-db.rules:enable-forward-rules g)
             (commit-runs-web g "h1")
             (setf (fdefinition 'late-action-464)
                   (lambda (event match)
                     (declare (ignore event match))
                     (push :second *late-events-464*)))
             (commit-runs-web g "h2")
             (is (equal '(:first :second) (reverse *late-events-464*))))
        (setf (fdefinition 'late-action-464) original)))))

(test a-solutionless-run-reports-no-inherited-inferences
  (with-rules-graph (g)
    (let* ((rule (write-web-hosts g))
           (compiled (graph-db.rules:compile-rule g rule))
           (report (graph-db.rules::%make-rule-report :inferences 999)))
      (is (null (graph-db.rules::%solutions compiled g report)))
      (is (= 0 (graph-db.rules:rule-report-inferences report))))))

(test the-full-path-does-not-recompile-a-non-recursive-rule
  (with-rules-graph (g)
    (write-rule g :name "unreached" :version "1" :family "rt-claim"
                  :head *unreached-head* :body *unreached-body*)
    (graph-db.rules:enable-forward-rules g)
    (commit-runs-web g "h1")
    (commit-runs-web g "h2")
    (let ((original (fdefinition 'graph-db.rules:compile-rule))
          (calls 0))
      (unwind-protect
           (progn
             (setf (fdefinition 'graph-db.rules:compile-rule)
                   (lambda (&rest args)
                     (incf calls)
                     (apply original args)))
             (seed-one g)
             (is (= 0 calls))
             (is (= 2 (length (unreached-hosts g)))))
        (setf (fdefinition 'graph-db.rules:compile-rule) original)))))

(test a-match-error-lands-on-failures
  (with-rules-graph (g)
    (with-production ("match-464" :version "1" :family rt-claim
                                  :body *web-watch-body*
                                  :action (note-firing "match-464"))
      (graph-db.rules:enable-forward-rules g)
      (commit-runs-web g "h1")
      (let ((original (fdefinition 'graph-db.rules::%solutions)))
        (unwind-protect
             (progn
               (setf (fdefinition 'graph-db.rules::%solutions)
                     (lambda (&rest args)
                       (if (and (> (length args) 3)
                                (eq '= (caar (fourth args))))
                           (error "boom")
                           (apply original args))))
               (commit-runs-web g "h2")
               (is (find-if (lambda (failure)
                              (and (equal "match-464" (car failure))
                                   (search "boom" (cdr failure))))
                            (getf (graph-db.rules:forward-rules-status g)
                                  :failures))))
          (setf (fdefinition 'graph-db.rules::%solutions) original))))))

;;; A retired rule's derivations are withdrawn (#477)

(defparameter *alarm-head*
  "(claim ?c rt-claim \"host\" ?k \"alarm\" nil nil)")
(defparameter *alarm-body*
  "(claim ?p rt-claim \"host\" ?k \"flag\" nil nil) (claim-current ?p)")
(defparameter *alarm-watch-body*
  "(claim ?p rt-claim \"host\" ?k \"alarm\" nil nil) (claim-current ?p)")

(defmacro with-retire-scenario ((g) &body body)
  "The issue's store: stored rules FLAG from UP and ALARM from FLAG,
each tracking currency, and the stored production WATCH over ALARM,
its action NOTE-MATCH onto the GLOBAL *MATCHES*, cleared first and
restored after: a LET binding is invisible to a drainer thread's
action."
  `(with-rules-graph (,g)
     (let ((saved *matches*))
       (setf *matches* '()
             (gethash "watch-action" graph-db.rules:*production-actions*)
             (note-match "watch"))
       (unwind-protect
            (progn
              (write-rule ,g :name "flag" :version "1" :family "rt-claim"
                          :head *flag-from-up-head*
                          :body *flag-from-up-body*)
              (write-rule ,g :name "alarm" :version "1" :family "rt-claim"
                          :head *alarm-head* :body *alarm-body*)
              (with-transaction ((graph-db::transaction-manager ,g))
                (graph-db.rules:make-production
                 :graph ,g :name "watch" :version "1" :family "rt-claim"
                 :body *alarm-watch-body* :salience 0 :writes '()
                 :action "watch-action"))
              ,@body)
         (setf *matches* saved)
         (remhash "watch-action" graph-db.rules:*production-actions*)))))

(defun producer-records (g producer &key (current t))
  "PRODUCER's DERIVED-FROM records, current only unless CURRENT is NIL."
  (let ((all (claims-by-producer g 'graph-db.rules:derivation producer)))
    (if current (remove-if-not #'claim-current-p all) all)))

(defun retired-rule-cascades (g &rest enable-args)
  "#477's acceptance scenario under ENABLE-ARGS: after RETIRE-RULE and
a step, FLAG and ALARM are gone with both sets of records, the watcher
heard one :LOST per ALARM claim, and RUN-RULES is quiet."
  (let ((caller (eq (getf enable-args :drain) :caller)))
    (flet ((drain () (when caller (caller-drains g))))
      (apply #'graph-db.rules:enable-forward-rules g enable-args)
      (commit-host-claim g "h1" "up" "scan-a")
      (commit-host-claim g "h2" "up" "scan-a")
      (drain)
      (is (= 2 (length (derived g 'rt-claim "alarm"))))
      (is (= 2 (length (matches "watch" :added))))
      (let ((report (graph-db.rules:retire-rule g "flag")))
        (is (eq :retired (graph-db.rules:rule-report-outcome report)))
        (is (equal "flag" (graph-db.rules:rule-report-rule-name report)))
        (is (= 2 (graph-db.rules:rule-report-swept report)))
        (is (= 2 (graph-db.rules:rule-report-records report))))
      (drain)
      (is (null (derived g 'rt-claim "flag")))
      (is (null (derived g 'rt-claim "alarm")))
      (is (null (producer-records g "rule/flag")))
      (is (null (producer-records g "rule/alarm")))
      (is (= 2 (length (producer-records g "rule/flag" :current nil))))
      (is (= 2 (length (matches "watch" :lost))))
      (is (null (firings g "watch")))
      (is-true (run-rules-is-quiet g)))))

(test a-retired-rules-derivations-cascade-under-drain-commit
  (with-retire-scenario (g)
    (retired-rule-cascades g)))

(test a-retired-rules-derivations-cascade-under-drain-caller
  (with-retire-scenario (g)
    (retired-rule-cascades g :drain :caller)))

(test a-retired-rules-dependent-keeps-a-premise-that-still-stands
  "#477: ALARM h1 also rests on a FLAG another producer wrote by hand;
retiring FLAG leaves that claim, ALARM h1 and its record of the
standing premise alone, and withdraws ALARM h2."
  (with-retire-scenario (g)
    (graph-db.rules:enable-forward-rules g)
    (commit-host-claim g "h1" "up" "scan-a")
    (commit-host-claim g "h2" "up" "scan-a")
    (commit-host-claim g "h1" "flag" "scan-b")
    (is (= 2 (length (derived g 'rt-claim "alarm"))))
    (is (= 2 (length (matches "watch" :added))))
    (graph-db.rules:retire-rule g "flag")
    (is (equal '("h1") (mapcar #'claim-subject-key
                               (derived g 'rt-claim "alarm"))))
    (let ((by-hand (find "scan-b" (claims-touching g 'rt-claim :host "h1"
                                                   :role :subject
                                                   :relation "flag")
                         :key #'claim-producer :test #'string=))
          (alarm (derived-subject g "alarm" "h1")))
      (is (and by-hand (claim-current-p by-hand)))
      (when alarm
        (is (= 1 (count-if #'claim-current-p
                           (derived-from-records g alarm))))))
    ;; A :LOST match has no bindings once its body no longer matches
    ;; (#466); the premise names the alarm withdrawn.
    (is (equal '("h2") (mapcar (lambda (m)
                                 (claim-subject-key
                                  (first (getf m :premises))))
                               (matches "watch" :lost))))
    (is-true (run-rules-is-quiet g))))

(test a-retired-rules-claims-stay-on-record
  "#477: retraction, not deletion -- PREMISES-OF and DEPENDENTS-OF still
answer through the retracted claims, and an :AS-OF read from before
the retirement sees them current."
  (with-retire-scenario (g)
    (graph-db.rules:enable-forward-rules g)
    (commit-host-claim g "h1" "up" "scan-a")
    (let ((flag (first (derived g 'rt-claim "flag")))
          (alarm (first (derived g 'rt-claim "alarm")))
          (before (graph-db.spacetime::%st-now)))
      (is (and flag alarm))
      (sleep 0.01)
      (graph-db.rules:retire-rule g "flag")
      (when (and flag alarm)
        (is (equal (list (graph-db:id alarm))
                   (mapcar #'graph-db:id
                           (graph-db.rules:dependents-of g flag))))
        (is (null (graph-db.rules:dependents-of g flag :current t)))
        (is (equal (list (graph-db:id flag))
                   (mapcar #'graph-db:id
                           (graph-db.rules:premises-of g alarm))))
        (let ((then (claims-by-producer g 'rt-claim "rule/flag"
                                        :as-of before)))
          (is (= 1 (length then)))
          (is (every #'claim-current-p then)))
        (is (null (derived g 'rt-claim "flag")))))))

(test a-rewritten-retired-rule-re-opens-its-claims-as-kept
  "#477: the rule enabled again does nothing until RUN-RULE, which
re-opens the same claims and reports them KEPT; the step cascades and
RUN-RULES is quiet."
  (with-retire-scenario (g)
    (graph-db.rules:enable-forward-rules g)
    (commit-host-claim g "h1" "up" "scan-a")
    (commit-host-claim g "h2" "up" "scan-a")
    (let ((ids (sort (mapcar #'graph-db:id (derived g 'rt-claim "flag"))
                     #'string< :key #'princ-to-string)))
      (graph-db.rules:retire-rule g "flag")
      (is (null (derived g 'rt-claim "alarm")))
      (with-transaction ((graph-db::transaction-manager g))
        (let ((r (copy (first (graph-db:index-lookup
                               g 'graph-db.rules:rule
                               '(graph-db.rules::name) "flag")))))
          (setf (graph-db.rules:rule-enabled r) t)
          (save r)))
      (is (null (derived g 'rt-claim "flag")))
      (let ((report (graph-db.rules:run-rule g "flag")))
        (is (= 2 (graph-db.rules:rule-report-kept report)))
        (is (zerop (graph-db.rules:rule-report-derived report))))
      ;; EQUALP: ids are byte vectors, and EQUAL on vectors is identity;
      ;; the node cache made EQUAL pass on SBCL by handing back the same
      ;; objects, and ECL re-read the claims after the re-open (GH #497).
      (is (equalp ids
                  (sort (mapcar #'graph-db:id (derived g 'rt-claim "flag"))
                        #'string< :key #'princ-to-string)))
      (is (= 2 (length (derived g 'rt-claim "alarm"))))
      (is (= 4 (length (matches "watch" :added))))
      (is (= 2 (length (producer-records g "rule/flag"))))
      (is-true (run-rules-is-quiet g)))))

(test a-retired-production-withdraws-its-firings-without-hearing-lost
  "#477: retiring the stored production retracts its firings and their
records, deletes its record, and its own action hears no :LOST."
  (with-retire-scenario (g)
    (graph-db.rules:enable-forward-rules g)
    (commit-host-claim g "h1" "up" "scan-a")
    (commit-host-claim g "h2" "up" "scan-a")
    (is (= 2 (length (firings g "watch"))))
    (let ((report (graph-db.rules:retire-rule g "watch")))
      (is (eq :retired (graph-db.rules:rule-report-outcome report)))
      (is (= 2 (graph-db.rules:rule-report-swept report)))
      (is (= 2 (graph-db.rules:rule-report-records report))))
    (is (null (firings g "watch")))
    (is (null (graph-db.rules:find-production g "watch")))
    (is (null (matches "watch" :lost)))
    (is (null (producer-records g "production/watch")))
    (is (= 2 (length (derived g 'rt-claim "alarm"))))
    (is-true (run-rules-is-quiet g))))

(test retiring-a-name-with-no-stored-rule-or-production-signals
  (with-retire-scenario (g)
    (signals error (graph-db.rules:retire-rule g "nobody"))
    (unwind-protect
         (progn
           (graph-db.rules:def-rule "in-image" :version "1"
             :family rt-claim :head *alarm-head* :body *alarm-body*)
           (signals error (graph-db.rules:retire-rule g "in-image")))
      (graph-db.rules:undef-rule "in-image"))))

;;; aggregate-all in a rule body (GH #123, aggregation design D9)

(defparameter *rl5-busy-head*
  "(claim ?c rt-claim \"host\" ?h \"busy\" \"app\" \"all\")")
(defparameter *rl5-busy-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" ?a)
   (aggregate-all count (claim ?q rt-claim \"host\" ?h \"runs\" \"app\" ?b) ?n)
   (> ?n 1)")

(test rl5-aggregate-in-a-rule-body
  "A rule body may count with aggregate-all: h1 runs two apps, h2 one,
so one claim is derived."
  (with-rules-graph (g)
    (seed g)
    (let* ((r (write-rule g :name "busy-hosts" :version "1"
                            :family "rt-claim"
                            :head *rl5-busy-head* :body *rl5-busy-body*))
           (report (graph-db.rules:run-rule g r)))
      (is (= 1 (graph-db.rules:rule-report-derived report)))
      (is (= 1 (length (derived g 'rt-claim "busy-hosts")))))))

;;; reachable/3 and k-hop/4 in a rule body (GH #123, design D9)

(graph-db:def-edge rl5-link () () :graph-db-rules-test)

(defun rl5-link-web-to-db (g)
  "An rl5-link edge from h1's \"runs web\" claim to its \"runs db\" claim."
  (let* ((runs (claims-touching g 'rt-claim :host "h1" :role :subject
                                :relation "runs"))
         (web (find "web" runs :key #'claim-object-key :test #'string=))
         (db (find "db" runs :key #'claim-object-key :test #'string=)))
    (with-transaction ((graph-db::transaction-manager g))
      (make-rl5-link :graph g :from web :to db))))

(defparameter *rl5-linked-head*
  "(claim ?c rt-claim \"host\" ?h \"linked\" \"app\" ?a2)")
(defparameter *rl5-reachable-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\")
   (reachable ?p ?q rl5-link)
   (claim ?q rt-claim \"host\" ?h2 \"runs\" \"app\" ?a2)")
(defparameter *rl5-k-hop-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\")
   (k-hop ?p 1 ?q rl5-link)
   (claim ?q rt-claim \"host\" ?h2 \"runs\" \"app\" ?a2)")

(test rl5-reachable-in-a-rule-body
  "A rule body may close over an edge type with reachable: one claim
reached, one derived."
  (with-rules-graph (g)
    (seed g)
    (rl5-link-web-to-db g)
    (let* ((r (write-rule g :name "linked" :version "1" :family "rt-claim"
                            :head *rl5-linked-head*
                            :body *rl5-reachable-body*))
           (report (graph-db.rules:run-rule g r)))
      (is (= 1 (graph-db.rules:rule-report-derived report))))))

(test rl5-k-hop-in-a-rule-body
  "A rule body may step with k-hop: one claim at one hop, one derived."
  (with-rules-graph (g)
    (seed g)
    (rl5-link-web-to-db g)
    (let* ((r (write-rule g :name "hop-linked" :version "1"
                            :family "rt-claim"
                            :head *rl5-linked-head* :body *rl5-k-hop-body*))
           (report (graph-db.rules:run-rule g r)))
      (is (= 1 (graph-db.rules:rule-report-derived report))))))

;;; The compiled query cache in the rules lane (GH #376, design D5)

(test cq-rules-rounds-use-the-cache
  "A rule run twice compiles its body's shape once and runs it
compiled the second time, deriving the same claims."
  (with-rules-graph (g)
    (seed g)
    (graph-db:clear-query-cache)
    (let* ((r (write-web-hosts g))
           (first (graph-db.rules:run-rule g r))
           (second (graph-db.rules:run-rule g r))
           (stats (graph-db:query-cache-stats)))
      (is (= 2 (graph-db.rules:rule-report-derived first)))
      (is (= 2 (graph-db.rules:rule-report-kept second)))
      (is (= 0 (graph-db.rules:rule-report-swept second)))
      (is (plusp (getf stats :compiles)))
      (is (plusp (getf stats :hits)))
      (is (= 2 (length (derived g 'rt-claim "web-hosts")))))))

;;; A not over a derived relation after the derivation is lost (GH #479)

(defparameter *nb-flagged-head*
  "(claim ?c rt-claim \"host\" ?h \"nb-flagged\" nil nil)")
(defparameter *nb-flagged-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"db\") (claim-current ?p)")
(defparameter *nb-clean-head*
  "(claim ?c rt-claim \"host\" ?h \"nb-clean\" nil nil)")
(defparameter *nb-clean-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\") (claim-current ?p)
   (not (claim ?r rt-claim \"host\" ?h \"nb-flagged\" nil nil))")
(defparameter *nb-clean-now-head*
  "(claim ?c rt-claim \"host\" ?h \"nb-clean-now\" nil nil)")
(defparameter *nb-clean-now-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\") (claim-current ?p)
   (not (if (claim ?r rt-claim \"host\" ?h \"nb-flagged\" nil nil)
            (claim-current ?r)))")

(defun nb-hosts (g name)
  (sort (mapcar #'claim-subject-key (derived g 'rt-claim name)) #'string<))

(defun not-over-a-lost-derivation (g &rest enable-args)
  "GH #479.  NB-FLAGGED is derived from h1's \"runs db\"; NB-CLEAN says
plain NOT over it, NB-CLEAN-NOW the current-only form.  Retracting the
premise retracts the derivation, which stays on record: plain NOT stays
blocked for h1, the IF form fires.  RUN-RULES agrees with both after
each commit, so nothing else reports the difference."
  (write-rule g :name "nb-flagged" :version "1" :family "rt-claim"
                :head *nb-flagged-head* :body *nb-flagged-body*)
  (write-rule g :name "nb-clean" :version "1" :family "rt-claim"
                :head *nb-clean-head* :body *nb-clean-body*)
  (write-rule g :name "nb-clean-now" :version "1" :family "rt-claim"
                :head *nb-clean-now-head* :body *nb-clean-now-body*)
  (apply #'graph-db.rules:enable-forward-rules g enable-args)
  (flet ((settle ()
           (when (eq (getf enable-args :drain) :caller)
             (graph-db.rules:forward-step g))))
    (seed g)                            ; h1 runs db: flagged
    (settle)
    (is (equal '("h1") (nb-hosts g "nb-flagged")))
    (is (equal '("h2") (nb-hosts g "nb-clean")))
    (is (equal '("h2") (nb-hosts g "nb-clean-now")))
    (is-true (run-rules-is-quiet g))
    (retract-claim (find "db" (claims-touching g 'rt-claim :host "h1"
                                               :role :subject
                                               :relation "runs")
                         :key #'claim-object-key :test #'string=))
    (settle)
    (is (null (nb-hosts g "nb-flagged")) "the derivation is lost")
    (is-false (claim-current-p
               (derived-subject g "nb-flagged" "h1" :current nil))
              "lost by retraction: still on record")
    (is (equal '("h2") (nb-hosts g "nb-clean"))
        "plain NOT still sees the retracted record")
    (is (equal '("h1" "h2") (nb-hosts g "nb-clean-now"))
        "the current-only form fires for h1")
    (is-true (run-rules-is-quiet g))))

(test plain-not-over-a-lost-derivation-stays-blocked-the-if-form-fires
  (with-rules-graph (g)
    (not-over-a-lost-derivation g)))

(test plain-not-over-a-lost-derivation-under-drain-caller
  (with-rules-graph (g)
    (not-over-a-lost-derivation g :drain :caller)))

;;; The current-only form written with AND (#515)

(defparameter *nb-clean-and-head*
  "(claim ?c rt-claim \"host\" ?h \"nb-clean-and\" nil nil)")
(defparameter *nb-clean-and-body*
  "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\") (claim-current ?p)
   (not (and (claim ?r rt-claim \"host\" ?h \"nb-flagged\" nil nil)
             (claim-current ?r)))")

(defun and-under-not-over-a-lost-derivation (g &rest enable-args)
  "#515: NB-CLEAN-AND says the current-only negation with AND.  It is
blocked for h1 while NB-FLAGGED is derived and fires once the
derivation is lost, and RUN-RULES agrees after each commit."
  (write-rule g :name "nb-flagged" :version "1" :family "rt-claim"
                :head *nb-flagged-head* :body *nb-flagged-body*)
  (write-rule g :name "nb-clean-and" :version "1" :family "rt-claim"
                :head *nb-clean-and-head* :body *nb-clean-and-body*)
  (apply #'graph-db.rules:enable-forward-rules g enable-args)
  (flet ((settle ()
           (when (eq (getf enable-args :drain) :caller)
             (graph-db.rules:forward-step g))))
    (seed g)
    (settle)
    (is (equal '("h2") (nb-hosts g "nb-clean-and")))
    (is-true (run-rules-is-quiet g))
    (retract-claim (find "db" (claims-touching g 'rt-claim :host "h1"
                                               :role :subject
                                               :relation "runs")
                         :key #'claim-object-key :test #'string=))
    (settle)
    (is (null (nb-hosts g "nb-flagged")) "the derivation is lost")
    (is (equal '("h1" "h2") (nb-hosts g "nb-clean-and"))
        "the AND form fires for h1")
    (is-true (run-rules-is-quiet g))))

(test and-under-not-fires-when-the-derivation-is-lost
  (with-rules-graph (g)
    (and-under-not-over-a-lost-derivation g)))

(test and-under-not-fires-under-drain-caller
  (with-rules-graph (g)
    (and-under-not-over-a-lost-derivation g :drain :caller)))

(test standing-query-problems-admits-and-under-not
  "#515: the AND form is admitted without a reason, as the IF form
is; a claim read under an AND that no NOT covers is a reason."
  (with-rules-graph (g)
    (is (null (graph-db.rules:standing-query-problems *nb-clean-and-body*
                                                      g)))
    (let ((problems
            (graph-db.rules:standing-query-problems
             "(claim ?p rt-claim \"host\" ?h \"up\" nil nil)
              (and (claim ?q rt-claim \"host\" ?h \"a\" nil nil)
                   (claim-current ?q))"
             g)))
      (is (and problems (search "nested under and" (first problems)))
          "~S" problems))))

(test standing-query-problems-on-both-negation-forms
  "GH #479: the call recorded in docs/rules.md, Two negations: plain NOT
over a derived relation is admitted without a reason, and so is the
current-only IF form."
  (with-rules-graph (g)
    (is (null (graph-db.rules:standing-query-problems *nb-clean-body* g)))
    (is (null (graph-db.rules:standing-query-problems *nb-clean-now-body*
                                                      g)))))

;;; A geometric test in a forward body (GH #506): a membership follows
;;; the centre it was derived from.

(defparameter *pw-member-head*
  "(claim ?c rt-claim \"item\" ?i \"in\" \"region\" ?g)")
(defparameter *pw-member-body*
  "(claim ?r rt-claim \"item\" ?i \"reads\" \"point\" ?x)
   (claim ?p rt-claim \"region\" ?g \"centre\" \"point\" ?q)
   (claim-current ?p)
   (point-within ?x ?q 30)")

(defun pw-claim (g subject-ns subject relation point)
  "One binary rt-claim whose object is POINT, in its own transaction."
  (with-transaction ((graph-db::transaction-manager g))
    (make-rt-claim-binary :graph g :subject-namespace subject-ns
                          :subject-key subject :relation relation
                          :object-namespace :point :object-key point
                          :producer "scan-z" :standing :observed)))

(defun pw-members (g)
  "The items the member rule currently holds in a region, sorted."
  (sort (mapcar #'claim-subject-key (derived g 'rt-claim "member"))
        #'string<))

(defun pw-seed (g centre)
  "Three readings and a region centred on CENTRE.  Returns the centre."
  (pw-claim g :item "i1" "reads" "80,50")
  (pw-claim g :item "i2" "reads" "20,50")
  (pw-claim g :item "i3" "reads" "90,50")
  (pw-claim g :region "g1" "centre" centre))

(test a-rule-reading-point-within-follows-its-centre
  "The centre retracted and another written is a delta on a premise:
the memberships that no longer hold are withdrawn and those that now
hold are derived, and RUN-RULES finds nothing left to do."
  (with-rules-graph (g)
    (write-rule g :name "member" :version "1" :family "rt-claim"
                  :head *pw-member-head* :body *pw-member-body*)
    (graph-db.rules:enable-forward-rules g)
    (let ((centre (pw-seed g "50,50")))
      (is (equal '("i1" "i2") (pw-members g)))
      (retract-claim centre)
      (is (null (pw-members g)))
      (pw-claim g :region "g1" "centre" "60,50")
      (is (equal '("i1" "i3") (pw-members g)))
      (is-true (run-rules-is-quiet g)))))

(test run-rules-reads-point-within-as-the-forward-step-does
  "The same store with no forward mode: one RUN-RULES gives the same
memberships."
  (with-rules-graph (g)
    (write-rule g :name "member" :version "1" :family "rt-claim"
                  :head *pw-member-head* :body *pw-member-body*)
    (let ((centre (pw-seed g "50,50")))
      (retract-claim centre)
      (pw-claim g :region "g1" "centre" "60,50")
      (graph-db.rules:run-rules g)
      (is (equal '("i1" "i3") (pw-members g))))))

(test a-standing-query-may-read-point-within
  (with-rules-graph (g)
    (is (null (graph-db.rules:standing-query-problems *pw-member-body* g)))
    (is (null (graph-db.rules:standing-query-problems
               "(claim ?r rt-claim \"item\" ?i \"reads\" \"point\" ?x)
                (point-distance ?x \"50,50\" ?d) (< ?d 30)"
               g)))))
