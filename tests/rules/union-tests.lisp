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
            (graph-db.rules:run-rule union-g (union-rule union-g))))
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
            (graph-db.rules:run-rule union-g (union-rule union-g))))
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
            (graph-db.rules:run-rule union-g (union-rule union-g))))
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
            (graph-db.rules:run-rule union-g (union-rule union-g))))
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
              (graph-db.rules:run-rule union-g (union-rule union-g))))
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
      (graph-db.rules:run-rule union-g union-record)
      (let ((union-report
              (graph-db.rules:run-rule union-g union-record)))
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
      (graph-db.rules:run-rule union-g union-record)
      (is (= 2 (length (union-claims union-g))))
      (union-deploy union-g "web" "h3" (ts 2026 2 15) (ts 2026 4 15))
      (let ((union-report
              (graph-db.rules:run-rule union-g union-record)))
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
