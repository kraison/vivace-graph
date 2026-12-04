;;;; tests/rules/union-tests.lisp -- derived validity §7 (#509).

(in-package #:graph-db/rules-test)

(in-suite rules-suite)

(defparameter *union-head*
  "(claim ?c rtt-claim \"app\" ?a \"up\" nil nil)")

(defparameter *union-body*
  "(claim ?p rtt-claim \"app\" ?a \"deployed-on\" \"host\" ?h)
   (claim-current ?p)")

(defparameter *union-rt-head*
  "(claim ?c rt-claim \"app\" ?a \"up\" nil nil)")

(defparameter *union-rt-body*
  "(claim ?p rt-claim \"app\" ?a \"deployed-on\" \"host\" ?h)
   (claim-current ?p)")

(defun union-deploy (union-g union-app union-host union-from
                     &optional union-to)
  "One deployment of APP on HOST over [FROM, TO], open at TO NIL."
  (with-transaction ((graph-db::transaction-manager union-g))
    (make-rtt-claim-binary
     :graph union-g :subject-namespace :app :subject-key union-app
     :relation "deployed-on" :object-namespace :host
     :object-key union-host :producer "deploy" :standing :observed
     :extent (if union-to
                 (interval union-from union-to)
                 (temporal-extent:make-interval
                  (temporal-extent:exact-bound union-from)
                  (temporal-extent:unknown-bound)
                  :semantics :validity :standing :observed)))))

(defun union-rule (union-g &rest union-args)
  "WRITE-RULE of the up rule; ARGS override its keywords."
  (apply #'write-rule union-g
         (append union-args
                 (list :name "up" :version "1" :family "rtt-claim"
                       :head *union-head* :body *union-body*))))

(defun union-claims (union-g)
  "All up claims, retracted ones included, as STATED-CLAIMS reads."
  (claims-by-relation union-g 'rtt-claim "up"))

(defun union-extent-is (union-extent union-from union-to)
  "True when EXTENT is exactly [FROM, TO], or open at TO NIL."
  (and (local-time:timestamp=
        union-from
        (temporal-extent:bound-latest
         (temporal-extent:extent-start union-extent)))
       (if union-to
           (local-time:timestamp=
            union-to
            (temporal-extent:bound-latest
             (temporal-extent:extent-end union-extent)))
           (temporal-extent:bound-unknown-p
            (temporal-extent:extent-end union-extent)))))

(defun union-write-order (union-g union-order)
  "Write the order test's three deployments in the sequence ORDER."
  (dolist (union-index union-order)
    (ecase union-index
      (1 (union-deploy union-g "web" "h1" (ts 2026 2 1)
                       (local-time:timestamp- (ts 2026 3 1) 1 :nsec)))
      (2 (union-deploy union-g "web" "h2" (ts 2026 3 1)
                       (ts 2026 3 31)))
      (3 (union-deploy union-g "web" "h3" (ts 2026 3 20)
                       (ts 2026 4 30))))))

(test union-overlapping-derivations-are-one-run
  "Derived validity §7.1: overlapping solutions merge into one run."
  (with-rules-graph (union-g)
    (union-deploy union-g "web" "h1" (ts 2026 2 1) (ts 2026 4 30))
    (union-deploy union-g "web" "h2" (ts 2026 3 1) (ts 2026 6 30))
    (let ((union-report
            (graph-db.rules:run-rule union-g (union-rule union-g)
                                    :history t)))
      (is (= 1 (graph-db.rules:rule-report-derived union-report))))
    (let ((union-current
            (remove-if-not #'claim-current-p (union-claims union-g))))
      (is (= 1 (length union-current)))
      (when union-current
        (let ((union-claim (first union-current)))
          (is-true (union-extent-is (claim-extent union-claim)
                                    (ts 2026 2 1) (ts 2026 6 30)))
          (is (= 2 (length
                    (graph-db.rules:premises-of
                     union-g union-claim)))))))))

(test union-a-gap-makes-two-runs
  "Derived validity §7.1: a gap between solutions keeps two runs."
  (with-rules-graph (union-g)
    (union-deploy union-g "web" "h1" (ts 2026 2 1) (ts 2026 2 28))
    (union-deploy union-g "web" "h2" (ts 2026 4 1) (ts 2026 4 30))
    (let ((union-report
            (graph-db.rules:run-rule union-g (union-rule union-g)
                                    :history t)))
      (is (= 2 (graph-db.rules:rule-report-derived union-report))))
    (let ((union-current
            (remove-if-not #'claim-current-p (union-claims union-g))))
      (is (= 2 (length union-current)))
      (is-true (find-if
                (lambda (c)
                  (union-extent-is (claim-extent c)
                                   (ts 2026 2 1) (ts 2026 2 28)))
                union-current))
      (is-true (find-if
                (lambda (c)
                  (union-extent-is (claim-extent c)
                                   (ts 2026 4 1) (ts 2026 4 30)))
                union-current)))))

(test union-abutting-derivations-are-one-run
  "Derived validity §7.1: one nanosecond of gap still abuts."
  (with-rules-graph (union-g)
    (union-deploy union-g "web" "h1" (ts 2026 2 1)
                  (local-time:timestamp- (ts 2026 3 1) 1 :nsec))
    (union-deploy union-g "web" "h2" (ts 2026 3 1) (ts 2026 3 31))
    (let ((union-report
            (graph-db.rules:run-rule union-g (union-rule union-g)
                                    :history t)))
      (is (= 1 (graph-db.rules:rule-report-derived union-report))))
    (let ((union-current
            (remove-if-not #'claim-current-p (union-claims union-g))))
      (is (= 1 (length union-current)))
      (when union-current
        (is-true (union-extent-is (claim-extent (first union-current))
                                  (ts 2026 2 1) (ts 2026 3 31)))))))

(test union-two-nanoseconds-apart-are-two-runs
  "Derived validity §7.1: two nanoseconds is more than the gap."
  (with-rules-graph (union-g)
    (union-deploy union-g "web" "h1" (ts 2026 2 1)
                  (local-time:timestamp- (ts 2026 3 1) 2 :nsec))
    (union-deploy union-g "web" "h2" (ts 2026 3 1) (ts 2026 3 31))
    (let ((union-report
            (graph-db.rules:run-rule union-g (union-rule union-g)
                                    :history t)))
      (is (= 2 (graph-db.rules:rule-report-derived union-report))))
    (let ((union-current
            (remove-if-not #'claim-current-p (union-claims union-g))))
      (is (= 2 (length union-current)))
      (is-true (find-if
                (lambda (c)
                  (union-extent-is
                   (claim-extent c)
                   (ts 2026 2 1)
                   (local-time:timestamp- (ts 2026 3 1) 2 :nsec)))
                union-current))
      (is-true (find-if
                (lambda (c)
                  (union-extent-is (claim-extent c)
                                   (ts 2026 3 1) (ts 2026 3 31)))
                union-current)))))

(test union-does-not-depend-on-order
  "Derived validity §7.1: the run is the union, in any solution order."
  (dolist (union-order '((1 2 3) (1 3 2) (2 1 3)
                         (2 3 1) (3 1 2) (3 2 1)))
    (with-rules-graph (union-g)
      (union-write-order union-g union-order)
      (let ((union-report
              (graph-db.rules:run-rule union-g (union-rule union-g)
                                      :history t)))
        (is (= 1 (graph-db.rules:rule-report-derived union-report))))
      (let ((union-current
              (remove-if-not #'claim-current-p (union-claims union-g))))
        (is (= 1 (length union-current)))
        (when union-current
          (is-true (union-extent-is (claim-extent (first union-current))
                                    (ts 2026 2 1) (ts 2026 4 30))))))))

(test union-an-open-run-absorbs-later-ones
  "Derived validity §7.1: an unknown end absorbs every later solution."
  (with-rules-graph (union-g)
    (union-deploy union-g "web" "h1" (ts 2026 2 1))
    (union-deploy union-g "web" "h2" (ts 2026 3 1) (ts 2026 3 31))
    (let ((union-report
            (graph-db.rules:run-rule union-g (union-rule union-g))))
      (is (= 1 (graph-db.rules:rule-report-derived union-report))))
    (let ((union-current
            (remove-if-not #'claim-current-p (union-claims union-g))))
      (is (= 1 (length union-current)))
      (when union-current
        (let ((union-extent (claim-extent (first union-current))))
          (is-true (union-extent-is union-extent (ts 2026 2 1) nil))
          (is-true (temporal-extent:bound-unknown-p
                    (temporal-extent:extent-end union-extent))))))))

(test union-leaves-a-non-temporal-family-alone
  "Derived validity §7.1: a non-temporal family keeps T4-R3's extent."
  (with-rules-graph (union-g)
    (with-transaction ((graph-db::transaction-manager union-g))
      (make-rt-claim-binary
       :graph union-g :subject-namespace :app :subject-key "web"
       :relation "deployed-on" :object-namespace :host
       :object-key "h1" :producer "deploy" :standing :observed
       :extent (interval (ts 2026 2 1) (ts 2026 4 30)))
      (make-rt-claim-binary
       :graph union-g :subject-namespace :app :subject-key "web"
       :relation "deployed-on" :object-namespace :host
       :object-key "h2" :producer "deploy" :standing :observed
       :extent (interval (ts 2026 3 1) (ts 2026 6 30))))
    (let ((union-report
            (graph-db.rules:run-rule
             union-g
             (union-rule union-g :family "rt-claim"
                         :head *union-rt-head*
                         :body *union-rt-body*))))
      (is (= 1 (graph-db.rules:rule-report-derived union-report))))
    (let ((union-current
            (remove-if-not
             #'claim-current-p
             (claims-by-relation union-g 'rt-claim "up"))))
      (is (= 1 (length union-current)))
      (when union-current
        (let ((union-extent (claim-extent (first union-current))))
          (is-true (or (union-extent-is union-extent
                                        (ts 2026 2 1) (ts 2026 4 30))
                       (union-extent-is union-extent
                                        (ts 2026 3 1) (ts 2026 6 30))))
          (is-false (union-extent-is union-extent
                                     (ts 2026 2 1) (ts 2026 6 30))))))))

(test union-a-second-run-is-quiet
  "Derived validity §7.1: the merged run reconciles as kept, not new."
  (with-rules-graph (union-g)
    (union-deploy union-g "web" "h1" (ts 2026 2 1) (ts 2026 4 30))
    (union-deploy union-g "web" "h2" (ts 2026 3 1) (ts 2026 6 30))
    (let ((union-record (union-rule union-g)))
      (graph-db.rules:run-rule union-g union-record :history t)
      (let ((union-report
              (graph-db.rules:run-rule union-g union-record :history t)))
        (is (= 0 (graph-db.rules:rule-report-derived union-report)))
        (is (= 1 (graph-db.rules:rule-report-kept union-report)))
        (is (= 0 (graph-db.rules:rule-report-swept union-report)))))))

(test union-a-rerun-follows-the-facts
  "Derived validity §7.1: a bridging solution merges the runs and
retracts the one whose start it moved away."
  (with-rules-graph (union-g)
    (union-deploy union-g "web" "h1" (ts 2026 2 1) (ts 2026 2 28))
    (union-deploy union-g "web" "h2" (ts 2026 4 1) (ts 2026 4 30))
    (let ((union-record (union-rule union-g)))
      (graph-db.rules:run-rule union-g union-record :history t)
      (is (= 2 (length (union-claims union-g))))
      (union-deploy union-g "web" "h3" (ts 2026 2 15) (ts 2026 4 15))
      (let ((union-report
              (graph-db.rules:run-rule union-g union-record :history t)))
        (is (= 1 (graph-db.rules:rule-report-kept union-report)))
        (is (= 1 (graph-db.rules:rule-report-swept union-report))))
      (is (= 2 (length (union-claims union-g))))
      (let ((union-current
              (remove-if-not #'claim-current-p (union-claims union-g))))
        (is (= 1 (length union-current)))
        (when union-current
          (is-true (union-extent-is (claim-extent (first union-current))
                                    (ts 2026 2 1) (ts 2026 4 30))))))))

(test union-merging-rule-p-scope
  "Derived validity §7.1: only a temporal :premises/:stated rule merges."
  (with-rules-graph (union-g)
    (let ((union-compiled
            (graph-db.rules:compile-rule union-g (union-rule union-g)))
          (union-none
            (graph-db.rules:compile-rule
             union-g (union-rule union-g :name "up-none"
                                 :extent-policy :none)))
          (union-rt
            (graph-db.rules:compile-rule
             union-g (union-rule union-g :name "up-rt"
                                 :family "rt-claim"
                                 :head *union-rt-head*
                                 :body *union-rt-body*))))
      (is-true (graph-db.rules::%merging-rule-p union-compiled))
      (is-false (graph-db.rules::%merging-rule-p union-none))
      (is-false (graph-db.rules::%merging-rule-p union-rt))
      (let ((graph-db.rules::*merging-suspended* t))
        (is-false (graph-db.rules::%merging-rule-p union-compiled))))))

(test union-merge-runs-keeps-its-input
  "Derived validity §7.1: %MERGE-RUNS returns fresh entries."
  (let* ((union-e1
           (interval (ts 2026 2 1)
                     (local-time:timestamp- (ts 2026 3 1) 1 :nsec)))
         (union-e2 (interval (ts 2026 3 1) (ts 2026 3 31)))
         (union-e3 (interval (ts 2026 3 15) (ts 2026 4 30)))
         (union-entries
           (list (cons (list :subject-namespace :app
                             :subject-key "web" :extent union-e1)
                       (list (cons "a" nil)))
                 (cons (list :subject-namespace :app
                             :subject-key "web" :extent union-e2)
                       (list (cons "b" nil)))
                 (cons (list :subject-namespace :app
                             :subject-key "web" :extent union-e3)
                       (list (cons "a" "other") (cons "c" nil)))))
         (union-before
           (mapcar (lambda (entry)
                     (list (getf (car entry) :extent)
                           (copy-tree (cdr entry))))
                   union-entries)))
    (let ((union-runs (graph-db.rules::%merge-runs union-entries)))
      (is (= 1 (length union-runs)))
      (when union-runs
        (is-true (union-extent-is
                  (getf (car (first union-runs)) :extent)
                  (ts 2026 2 1) (ts 2026 4 30)))))
    (loop for entry in union-entries
          for before in union-before
          do (is (eq (first before) (getf (car entry) :extent)))
             (is (equal (second before) (cdr entry))))))

;;; The delta paths: the tuple reconcile (derived validity §4).

(defparameter *union-served-head*
  "(claim ?c rtt-claim \"app\" ?a \"served\" nil nil)")

(defparameter *union-served-body*
  "(claim ?u rtt-claim \"app\" ?a \"up\" ?ons ?ok)
   (claim-current ?u)")

(defun union-live (g &optional (relation "up"))
  "The current claims of RELATION, earliest start first."
  (sort (remove-if-not #'claim-current-p
                       (claims-by-relation g 'rtt-claim relation))
        #'local-time:timestamp<
        :key (lambda (c)
               (bound-latest (extent-start (claim-extent c))))))

(defun union-forward (g)
  "The rule up stored, then forward mode on."
  (union-rule g)
  (graph-db.rules:enable-forward-rules g))

(defun union-gap-and-bridge (g)
  "Two runs with a gap, then the deployment bridging them; => the
February run's id before the bridge, and the bridging deployment."
  (union-deploy g "web" "h1" (ts 2026 2 1) (ts 2026 2 28))
  (union-deploy g "web" "h2" (ts 2026 4 1) (ts 2026 4 30))
  (let ((before (union-live g)))
    (is (= 2 (length before)))
    (values (and before (graph-db:id (first before)))
            (union-deploy g "web" "h3" (ts 2026 2 15) (ts 2026 4 15)))))

(test union-forward-a-second-derivation-extends-the-run
  (with-rules-graph (g)
    (union-forward g)
    (union-deploy g "web" "h1" (ts 2026 2 1) (ts 2026 4 30))
    (let ((before (union-live g)))
      (is (= 1 (length before)))
      (union-deploy g "web" "h2" (ts 2026 3 1) (ts 2026 6 30))
      (let ((live (union-live g)))
        (is (= 1 (length live)))
        (when (and before live)
          (is-true (union-extent-is (claim-extent (first live))
                                    (ts 2026 2 1) (ts 2026 6 30)))
          (is (equalp (graph-db:id (first before))
                      (graph-db:id (first live))))
          (is (= 2 (length (graph-db.rules:premises-of
                            g (first live))))))))
    (is (= 1 (length (union-claims g))))
    (is-true (run-rules-is-quiet g))))

(test union-forward-a-bridge-merges-two-runs
  "Review focus 1: one claim extended, the other retracted."
  (with-rules-graph (g)
    (union-forward g)
    (let ((february (union-gap-and-bridge g))
          (live (union-live g)))
      (is (= 1 (length live)))
      (when (and february live)
        (is-true (union-extent-is (claim-extent (first live))
                                  (ts 2026 2 1) (ts 2026 4 30)))
        (is (equalp february (graph-db:id (first live))))
        (is (= 3 (length (graph-db.rules:premises-of
                          g (first live)))))))
    ;; The April run is retracted, never deleted (D4).
    (is (= 2 (length (union-claims g))))
    (is-true (run-rules-is-quiet g))))

(test union-forward-late-data-extends-backwards
  (with-rules-graph (g)
    (union-forward g)
    (union-deploy g "web" "h1" (ts 2026 3 1) (ts 2026 3 31))
    (union-deploy g "web" "h2" (ts 2026 2 1) (ts 2026 3 15))
    (let ((live (union-live g))
          (gone (remove-if #'claim-current-p (union-claims g))))
      (is (= 1 (length live)))
      (when live
        (is-true (union-extent-is (claim-extent (first live))
                                  (ts 2026 2 1) (ts 2026 3 31)))
        (is (= 2 (length (graph-db.rules:premises-of
                          g (first live))))))
      ;; Identity carries the start: the March run is retracted.
      (is (= 1 (length gone)))
      (when gone
        (is-true (union-extent-is (claim-extent (first gone))
                                  (ts 2026 3 1) (ts 2026 3 31)))))
    (is-true (run-rules-is-quiet g))))

(test union-forward-losing-one-run-keeps-the-other
  "Review focus 2."
  (with-rules-graph (g)
    (union-forward g)
    (let ((february (union-deploy g "web" "h1"
                                  (ts 2026 2 1) (ts 2026 2 28))))
      (union-deploy g "web" "h2" (ts 2026 4 1) (ts 2026 4 30))
      (is (= 2 (length (union-live g))))
      (retract-claim february))
    (let ((live (union-live g)))
      (is (= 1 (length live)))
      (when live
        (is-true (union-extent-is (claim-extent (first live))
                                  (ts 2026 4 1) (ts 2026 4 30)))))
    (is (= 2 (length (union-claims g))))
    (is-true (run-rules-is-quiet g))))

(test union-forward-losing-a-bridge-splits-the-run
  (with-rules-graph (g)
    (union-forward g)
    (multiple-value-bind (february bridge) (union-gap-and-bridge g)
      (is (= 1 (length (union-live g))))
      (retract-claim bridge)
      (let ((live (union-live g)))
        (is (= 2 (length live)))
        (when (and february (= 2 (length live)))
          (is (equalp february (graph-db:id (first live))))
          (is-true (union-extent-is (claim-extent (first live))
                                    (ts 2026 2 1) (ts 2026 2 28)))
          (is-true (union-extent-is (claim-extent (second live))
                                    (ts 2026 4 1) (ts 2026 4 30)))
          ;; PREMISES-OF answers retracted records too; one is live.
          (is (= 1 (count-if #'claim-current-p
                             (derived-from-records g (first live))))))))
    ;; The April run was re-opened, not constructed again.
    (is (= 2 (length (union-claims g))))
    (is-true (run-rules-is-quiet g))))

(test union-forward-a-later-stratum-sees-the-run
  "Review focus 4: a rule reading the merged relation follows it in
the same step, when runs merge and when one is only extended."
  (with-rules-graph (g)
    (union-rule g)
    (union-rule g :name "served" :head *union-served-head*
                  :body *union-served-body*)
    (graph-db.rules:enable-forward-rules g)
    (union-gap-and-bridge g)
    (let ((served (union-live g "served")))
      (is (= 1 (length served)))
      (when served
        (is-true (union-extent-is (claim-extent (first served))
                                  (ts 2026 2 1) (ts 2026 4 30)))))
    (let ((late (union-deploy g "web" "h4"
                              (ts 2026 4 20) (ts 2026 6 30))))
      (flet ((both-end (end)
               (let ((up (union-live g))
                     (served (union-live g "served")))
                 (is (= 1 (length up)))
                 (is (= 1 (length served)))
                 (when (and up served)
                   (is-true (union-extent-is (claim-extent (first up))
                                             (ts 2026 2 1) end))
                   (is-true (union-extent-is
                             (claim-extent (first served))
                             (ts 2026 2 1) end))))))
        (both-end (ts 2026 6 30))
        ;; A loss that only shortens the run: nothing is retracted.
        (retract-claim late)
        (both-end (ts 2026 4 30))))
    (is-true (run-rules-is-quiet g))))

(test union-forward-a-full-pass-tells-the-later-stratum
  "A change under a NOT selects the tuples it can block (derived
validity §9); the run a premise extends in place in the same commit
still reaches the rule reading it."
  (with-rules-graph (g)
    (union-rule g :body (concatenate
                         'string *union-body*
                         " (not (claim ?m rtt-claim \"app\" ?a
                                       \"paused\" nil nil))"))
    (union-rule g :name "served" :head *union-served-head*
                  :body *union-served-body*)
    (graph-db.rules:enable-forward-rules g)
    (union-deploy g "web" "h1" (ts 2026 2 1) (ts 2026 4 30))
    ;; One commit: UNION-DEPLOY would commit the deployment alone.
    (with-transaction ((graph-db::transaction-manager g))
      (make-rtt-claim-binary
       :graph g :subject-namespace :app :subject-key "web"
       :relation "deployed-on" :object-namespace :host
       :object-key "h2" :producer "deploy" :standing :observed
       :extent (interval (ts 2026 3 1) (ts 2026 6 30)))
      (make-rtt-claim-unary
       :graph g :subject-namespace :app :subject-key "db"
       :relation "paused" :producer "ops" :standing :observed
       :extent (interval (ts 2026 1 1) (ts 2026 1 31))))
    (let ((up (union-live g))
          (served (union-live g "served")))
      (is (= 1 (length up)))
      (is (= 1 (length served)))
      (when (and up served)
        (is-true (union-extent-is (claim-extent (first up))
                                  (ts 2026 2 1) (ts 2026 6 30)))
        (is-true (union-extent-is (claim-extent (first served))
                                  (ts 2026 2 1) (ts 2026 6 30)))))
    (is-true (run-rules-is-quiet g))))

(test union-forward-follows-an-edited-premise
  "A premise whose period is edited in place: the run follows its
end, and moves its identity when the start moves."
  (with-rules-graph (g)
    (union-forward g)
    (let ((deployment (union-deploy g "web" "h1"
                                    (ts 2026 2 1) (ts 2026 4 30))))
      (flet ((edit (from to)
               (with-transaction ((graph-db::transaction-manager g))
                 (let ((copy (copy (graph-db:lookup-vertex
                                    (graph-db:id deployment)
                                    :graph g))))
                   (setf (claim-extent copy) (interval from to))
                   (save copy)))))
        (edit (ts 2026 2 1) (ts 2026 3 31))
        (let ((live (union-live g)))
          (is (= 1 (length live)))
          (when live
            (is-true (union-extent-is (claim-extent (first live))
                                      (ts 2026 2 1) (ts 2026 3 31)))))
        (is (= 1 (length (union-claims g))))
        (edit (ts 2026 3 1) (ts 2026 3 31))
        (let ((live (union-live g)))
          (is (= 1 (length live)))
          (when live
            (is-true (union-extent-is (claim-extent (first live))
                                      (ts 2026 3 1) (ts 2026 3 31)))))
        (is (= 2 (length (union-claims g))))))
    (is-true (run-rules-is-quiet g))))

(test union-forward-a-reopened-run-drops-its-stale-provenance
  "A run retracted by hand in the commit that loses one of its
premises is re-opened on what still supports it, and cites only that."
  (with-rules-graph (g)
    (union-forward g)
    (union-deploy g "web" "h1" (ts 2026 2 1) (ts 2026 2 28))
    (let ((second (union-deploy g "web" "h2"
                                (ts 2026 2 15) (ts 2026 3 31)))
          (run (first (union-live g))))
      (is (= 2 (count-if #'claim-current-p
                         (derived-from-records g run))))
      (with-transaction ((graph-db::transaction-manager g))
        (retract-claim run)
        (retract-claim second)))
    (let ((live (union-live g)))
      (is (= 1 (length live)))
      (when live
        (is-true (union-extent-is (claim-extent (first live))
                                  (ts 2026 2 1) (ts 2026 2 28)))
        (is (= 1 (count-if #'claim-current-p
                           (derived-from-records g (first live)))))))
    (is (= 1 (length (union-claims g))))
    (is-true (run-rules-is-quiet g))))
