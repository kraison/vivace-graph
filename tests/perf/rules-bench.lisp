;;;; Paging a namespace by key through the guarded runner (GH #451): the
;;;; first page against the last.  Own graph name and own schema so no
;;;; existing bench's work changes (the generation rule, suite.lisp).
;;;; Reported, not gated: the numbers go to the unit's issue.

(in-package #:graph-db/perf-test)

(defparameter *perf-paging-graph-name* :graph-db-perf-paging)

(eval-when (:load-toplevel :execute)
  (setf (gethash *perf-paging-graph-name* *schema-node-metadata*) nil))

(graph-db.spacetime:def-source pp-thing :graph-db-perf-paging
    ((thing-id :initarg :thing-id :accessor pp-thing-id))
  :identity     (:namespace :pp-things :key-slot thing-id)
  :space        :none
  :time         :none
  :attribution  (:licence "CC0-1.0" :citation "perf fixtures")
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

(graph-db.spacetime:def-claim-classes pp-claim :graph-db-perf-paging)

(defmacro with-perf-paging-graph ((g) &body body)
  "A fresh on-disk graph holding PP-CLAIM claims."
  (let ((d (gensym "DIR")))
    `(with-temp-directory (,d)
       (let ((,g (make-graph *perf-paging-graph-name* (namestring ,d)
                             :buffer-pool-size 4000)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defun pp-key (i) (format nil "k~5,'0D" i))

(defun pp-insert-claims (n &key (batch 500))
  "N unary claims under :PP-THINGS, one key each, one relation."
  (let ((i 0))
    (loop while (< i n) do
      (graph-db:with-transaction ()
        (dotimes (k (min batch (- n i)))
          (make-pp-claim-unary :subject-namespace :pp-things
                               :subject-key (pp-key i) :relation "rel"
                               :producer "perf" :standing :inferred)
          (incf i))))))

(defun pp-page (g after &key (limit 500))
  "One page of the namespace through the guard: the docs' paging text,
bounded by AFTER (a key) or unbounded for the first page.  Returns the
row count."
  (let ((text (if after
                  (format nil "(claim ?c pp-claim \"pp-things\" ?k ~
\"rel\" ?ons ?o) (> ?k ~S)" after)
                  "(claim ?c pp-claim \"pp-things\" ?k \"rel\" ?ons ?o)")))
    (multiple-value-bind (columns rows)
        (graph-db.query:run-guarded-prolog text g :limit limit)
      (declare (ignore columns))
      (length rows))))

(defun bench-claim-key-paging ()
  "GH #451: a 500-row page by key at the start of a namespace and at its
end, through RUN-GUARDED-PROLOG.  Before the key-bounded route the last
page cost every earlier key's claims; after, its own keys' claims plus
one comparison per earlier key.  KEY-PAGE-DEPTH-RATIO is last over
first."
  (let ((n (scale 20000)) (page 500))
    (with-perf-paging-graph (g)
      (pp-insert-claims n)
      (let ((graph-db::*query-default-max-inferences* 1000000)
            (graph-db::*query-default-timeout* 60)
            (last-bound (pp-key (- n page 1)))
            t-first t-last)
        (pp-page g nil :limit page)   ; warm-up, untimed
        (setf t-first (timed-seconds ("key-page-first-500")
                        (pp-page g nil :limit page)))
        (setf t-last (timed-seconds ("key-page-last-500")
                       (pp-page g last-bound :limit page)))
        (record "key-page-depth-ratio"
                :ratio (if (zerop t-first)
                           0
                           (float-3 (/ t-last t-first))))))))

;;;; A forward step against two derived-set sizes (#457): the step for a
;;;; one-claim commit resolves what it derives per identity, so its time
;;;; should not grow with the rule's standing derivation.  Own graph name
;;;; and schema, as above.  Reported, not gated: the numbers go to #457.

(defparameter *perf-forward-graph-name* :graph-db-perf-forward)

(eval-when (:load-toplevel :execute)
  (setf (gethash *perf-forward-graph-name* *schema-node-metadata*) nil))

(graph-db.spacetime:def-source pf-thing :graph-db-perf-forward
    ((thing-id :initarg :thing-id :accessor pf-thing-id))
  :identity     (:namespace :pf-things :key-slot thing-id)
  :space        :none
  :time         :none
  :attribution  (:licence "CC0-1.0" :citation "perf fixtures")
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

(graph-db.spacetime:def-claim-classes pf-claim :graph-db-perf-forward)
(graph-db.rules:def-rules-schema :graph-db-perf-forward)

(defmacro with-perf-forward-graph ((g) &body body)
  "A fresh on-disk graph holding PF-CLAIM claims and the rules schema."
  (let ((d (gensym "DIR")))
    `(with-temp-directory (,d)
       (let ((,g (make-graph *perf-forward-graph-name* (namestring ,d)
                             :buffer-pool-size 4000)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defun pf-insert-base (g from to &key (batch 500))
  "Unary \"base\" claims under :PF-THINGS for the keys FROM below TO."
  (let ((i from))
    (loop while (< i to) do
      (graph-db:with-transaction ((graph-db::transaction-manager g))
        (dotimes (k (min batch (- to i)))
          (make-pf-claim-unary :graph g :subject-namespace :pf-things
                               :subject-key (format nil "k~7,'0D" i)
                               :relation "base" :producer "perf"
                               :standing :observed)
          (incf i))))))

(defun pf-forward-step-seconds (n)
  "A store at its fixpoint with N claims derived by one rule from N
base claims, forward mode on; then one more base claim committed.  =>
the wall seconds of that commit, the step included (it runs on the
committing thread before WITH-TRANSACTION returns)."
  (with-perf-forward-graph (g)
    (pf-insert-base g 0 n)
    (graph-db:with-transaction ((graph-db::transaction-manager g))
      (graph-db.rules:make-rule
       :graph g :name "pf-derived" :version "1" :family "pf-claim"
       :head "(claim ?c pf-claim \"pf-things\" ?k \"derived\" nil nil)"
       :body "(claim ?p pf-claim \"pf-things\" ?k \"base\" nil nil)"))
    (let ((graph-db.rules::*rules-max-solutions* (* 2 n))
          (graph-db::*query-default-max-inferences* (* 100 n))
          (graph-db::*query-default-timeout* 600))
      (graph-db.rules:enable-forward-rules g))
    ;; The ratio is vacuous unless the store is at a fixpoint of N: a
    ;; refused RUN-RULES would leave nothing for the step to read past.
    (let ((standing (length (graph-db.spacetime:claims-by-producer
                             g 'pf-claim "rule/pf-derived"))))
      (unless (= n standing)
        (error "fixpoint at N=~D has ~D derived claims" n standing)))
    ;; One untimed commit first: the compiled-rule cache and first-use
    ;; costs are a constant that would dilute an O(N) residue.
    (pf-insert-base g n (1+ n))
    (let ((start (get-internal-real-time))
          (key (format nil "k~7,'0D" (1+ n))))
      (pf-insert-base g (1+ n) (+ n 2))
      (prog1 (/ (- (get-internal-real-time) start)
                (float internal-time-units-per-second 1.0d0))
        ;; A step that failed or derived nothing has no time worth
        ;; recording: say so instead of reporting a fast miss.
        (let ((status (graph-db.rules:forward-rules-status g))
              (derived (graph-db.spacetime:claims-touching
                        g 'pf-claim :pf-things key
                        :role :subject :relation "derived" :current t)))
          (when (or (getf status :failures) (/= 1 (length derived)))
            (error "forward step at N=~D derived ~D, status ~S"
                   n (length derived) status)))))))

(defun bench-forward-step-reads (&key (n (scale 20000)))
  "GH #457: one forward step on a store with N/10 derived claims under
the touched rule, and one on a store with N.  FORWARD-STEP-SCALE-RATIO
is large over small: near 1 when the step reads per identity, near 10
when it reads the producer's derivation.  The suite's N keeps RUN-PERF
short; the acceptance run is :N 100000 by hand (the numbers on #457)."
  (let ((small (pf-forward-step-seconds (max 1 (floor n 10))))
        (large (pf-forward-step-seconds n)))
    (record "forward-step-small" :ms (float-3 (* 1000 small)))
    (record "forward-step-large" :ms (float-3 (* 1000 large)))
    (record "forward-step-scale-ratio"
            :ratio (if (zerop small) 0 (float-3 (/ large small))))))

(defun bench-rules-rerun ()
  "Unit 6 (GH #376): one rule over N base claims run K times through
RUN-RULE, the same body every time: the shape a compiled-query cache
serves.  Before the cache every run interprets the body afresh; after,
the second run compiles it and the rest run compiled.  Runs per second."
  (let ((n (scale 2000)) (k (scale 20)))
    (with-perf-forward-graph (g)
      (pf-insert-base g 0 n)
      (let ((rule (graph-db:with-transaction
                      ((graph-db::transaction-manager g))
                    (graph-db.rules:make-rule
                     :graph g :name "pf-rerun" :version "1"
                     :family "pf-claim"
                     ;; FORMAT joins the lines: a bare ~ was read
                     ;; as an eighth argument and the rule refused.
                     :head (format nil "(claim ?c pf-claim ~
\"pf-things\" ?k \"derived\" nil nil)")
                     :body (format nil "(claim ?p pf-claim ~
\"pf-things\" ?k \"base\" nil nil)"))))
            (graph-db.rules::*rules-max-solutions* (* 2 n))
            (graph-db::*query-default-max-inferences* (* 100 n))
            (graph-db::*query-default-timeout* 600))
        (timed-ops ("rules-rerun" k)
          (dotimes (i k)
            (graph-db.rules:run-rule g rule)))))))

;;;; Things a rule makes (#649): one rule concluding about THING-KEY
;;;; "inc"/K for each base claim, over things already there and over
;;;; things it must make.  Reported, not gated: the numbers go to #649.

(defun pm-key (i) (format nil "inc/k~7,'0D" i))

(defun pm-insert-things (g from to &key (batch 500))
  (let ((i from))
    (loop while (< i to) do
      (graph-db:with-transaction ((graph-db::transaction-manager g))
        (dotimes (k (min batch (- to i)))
          (make-pf-thing :graph g :thing-id (pm-key i))
          (incf i))))))

(defun pm-make-rule (g)
  (graph-db:with-transaction ((graph-db::transaction-manager g))
    (graph-db.rules:make-rule
     :graph g :name "pm-open" :version "1" :family "pf-claim"
     :head (format nil "(claim ?c pf-claim \"pf-things\" ~
(thing-key \"inc\" ?k) \"open\" nil nil)")
     :body "(claim ?p pf-claim \"pf-things\" ?k \"base\" nil nil)")))

(defmacro with-pm-limits ((n) &body body)
  "BODY with the rails wide enough for N conclusions and PF-THINGS'
maker registered."
  `(let ((graph-db.rules::*rules-max-solutions* (* 2 ,n))
         (graph-db::*query-default-max-inferences* (* 100 ,n))
         (graph-db::*query-default-timeout* 600))
     (graph-db.rules:register-thing-maker
      :pf-things (lambda (graph namespace key)
                   (declare (ignore namespace))
                   (make-pf-thing :graph graph :thing-id key)))
     (unwind-protect (progn ,@body)
       (graph-db.rules:unregister-thing-maker :pf-things))))

(defun pm-full-run-ms (n there-p)
  "One full run of N conclusions, the things made first when THERE-P."
  (with-perf-forward-graph (g)
    (with-pm-limits (n)
      (pf-insert-base g 0 n)
      (when there-p (pm-insert-things g 0 n))
      (let* ((rule (pm-make-rule g))
             (start (get-internal-real-time))
             (report (graph-db.rules:run-rule g rule)))
        (prog1 (/ (- (get-internal-real-time) start)
                  (/ internal-time-units-per-second 1000.0d0))
          (unless (and (= n (graph-db.rules:rule-report-derived report))
                       (= (if there-p 0 n)
                          (graph-db.rules:rule-report-made report)))
            (error "made-things run at N=~D: ~S" n report)))))))

(defun pm-forward-step-ms (n steps there-p)
  "The median commit of one base claim, its forward step included, on a
store of N conclusions."
  (with-perf-forward-graph (g)
    (with-pm-limits (n)
      (pf-insert-base g 0 n)
      (pm-insert-things g 0 (if there-p (+ n steps) n))
      (pm-make-rule g)
      (graph-db.rules:enable-forward-rules g)
      (prog1
          (pu-median
           (loop for i from n below (+ n steps)
                 collect (let ((start (get-internal-real-time)))
                           (pf-insert-base g i (1+ i))
                           (/ (- (get-internal-real-time) start)
                              (/ internal-time-units-per-second
                                 1000.0d0)))))
        (let ((open (length (graph-db.spacetime:claims-by-producer
                             g 'pf-claim "rule/pm-open"))))
          (unless (= open (+ n steps))
            (error "made-things steps at N=~D: ~D open" n open)))))))

(defun bench-rule-made-things (&key (n (scale 400)) (steps (scale 40)))
  "GH #649: a full run of N conclusions and a forward step of one, over
things that are there and things the rule makes.  N is small: a run that
derives many claims is quadratic in them (#658)."
  (record "rule-things-there-run" :ms (float-3 (pm-full-run-ms n t)))
  (record "rule-things-made-run" :ms (float-3 (pm-full-run-ms n nil)))
  (record "rule-things-there-step"
          :ms (float-3 (pm-forward-step-ms n steps t)))
  (record "rule-things-made-step"
          :ms (float-3 (pm-forward-step-ms n steps nil))))

;;;; A forward step whose rule merges several derivations of one base
;;;; tuple into a run (#509): on the forward and lost-premise paths the
;;;; step re-derives the whole tuple, so its cost grows with that
;;;; tuple's derivations, not with the store.  A second, non-temporal
;;;; head family keeps the same step on the older path, where a delta
;;;; is reconciled claim by claim.  Own graph name and schema, as
;;;; above.  Reported, not gated: the numbers go to #509.

(defparameter *perf-union-graph-name* :graph-db-perf-union)

(eval-when (:load-toplevel :execute)
  (setf (gethash *perf-union-graph-name* *schema-node-metadata*) nil))

(graph-db.spacetime:def-claim-classes pu-claim :graph-db-perf-union
  :temporal t)

(graph-db.spacetime:def-claim-classes pu-flat :graph-db-perf-union)

(graph-db.rules:def-rules-schema :graph-db-perf-union)

(defmacro with-perf-union-graph ((g) &body body)
  "A fresh on-disk graph holding PU-CLAIM and PU-FLAT claims and the
rules schema."
  (let ((d (gensym "DIR")))
    `(with-temp-directory (,d)
       (let ((,g (make-graph *perf-union-graph-name* (namestring ,d)
                             :buffer-pool-size 4000)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defun pu-ts (year month day)
  "A UTC timestamp at the start of DAY."
  (local-time:encode-timestamp 0 0 0 0 day month year
                               :timezone local-time:+utc-zone+))

(defparameter +pu-first+ (pu-ts 2026 1 1))
(defparameter +pu-last+ (pu-ts 2027 12 31))

(defun pu-deployment-start (i)
  "Deployment I's validity start: +PU-FIRST+ plus I days.  A day is
86400 seconds, so this stays UTC-safe."
  (local-time:timestamp+ +pu-first+ (* i 86400) :sec))

(defun pu-write-deployment (g i)
  "One deployment of \"web\" onto host hI, valid from its start through
+PU-LAST+, in the current transaction."
  (make-pu-claim-binary
   :graph g
   :subject-namespace :app
   :subject-key "web"
   :relation "deployed-on"
   :object-namespace :host
   :object-key (format nil "h~4,'0D" i)
   :producer "perf" :standing :observed
   :extent (graph-db.spacetime:make-interval
            (graph-db.spacetime:exact-bound (pu-deployment-start i))
            (graph-db.spacetime:exact-bound +pu-last+))))

(defun pu-insert-deployments (g from to)
  "Deployments FROM below TO, in batches of 500."
  (let ((i from))
    (loop while (< i to) do
      (graph-db:with-transaction ((graph-db::transaction-manager g))
        (dotimes (k (min 500 (- to i)))
          (pu-write-deployment g i)
          (incf i))))))

(defun pu-timed-deployment-ms (g i)
  "Commit deployment I in its own transaction.  => the wall
milliseconds of the commit, its forward step included."
  (let ((start (get-internal-real-time)))
    (graph-db:with-transaction ((graph-db::transaction-manager g))
      (pu-write-deployment g i))
    (/ (* 1000 (- (get-internal-real-time) start))
       (float internal-time-units-per-second 1.0d0))))

(defun pu-median (values)
  "The median of VALUES, the odd count PU-FORWARD-STEP-MS gives it."
  (let ((sorted (sort (copy-list values) #'<)))
    (nth (floor (length sorted) 2) sorted)))

(defun pu-forward-step-ms (n merging-p)
  "A store holding N deployments of \"web\", all valid over one period
and each derived by rule \"pu-up\"; forward mode on.  => the median
milliseconds of the next five one-deployment commits' steps, after one
untimed commit.  MERGING-P derives into the temporal PU-CLAIM, where
the tuple reconcile re-derives the whole base tuple on each step;
otherwise into PU-FLAT, where the step reconciles by delta."
  (let* ((family (if merging-p 'pu-claim 'pu-flat))
         (family-name (if merging-p "pu-claim" "pu-flat")))
    (with-perf-union-graph (g)
      (pu-insert-deployments g 0 n)
      (graph-db:with-transaction ((graph-db::transaction-manager g))
        (graph-db.rules:make-rule
         :graph g :name "pu-up" :version "1" :family family-name
         :head (format nil "(claim ?c ~A \"app\" ?a \"up\" nil nil)"
                       family-name)
         :body (format nil "(claim ?p pu-claim \"app\" ?a ~
\"deployed-on\" \"host\" ?h) (claim-current ?p)")))
      (let ((graph-db.rules::*rules-max-solutions* (max 1000 (* 2 n)))
            (graph-db::*query-default-max-inferences*
              (max 10000 (* 100 n)))
            (graph-db::*query-default-timeout* 600))
        (graph-db.rules:enable-forward-rules g))
      ;; The figures are vacuous unless the store is at a fixpoint of
      ;; one claim: a refused or split run would time something else.
      (let ((standing (length (graph-db.spacetime:claims-by-producer
                               g family "rule/pu-up"))))
        (unless (= 1 standing)
          (error "fixpoint at N=~D has ~D derived claims" n standing)))
      ;; One untimed commit first, so a first-use cost does not dilute
      ;; the step measured.
      (pu-timed-deployment-ms g n)
      (let ((times (loop for i from (1+ n) below (+ n 6)
                         collect (pu-timed-deployment-ms g i))))
        (let ((status (graph-db.rules:forward-rules-status g))
              (derived (length (graph-db.spacetime:claims-by-producer
                                g family "rule/pu-up"))))
          (when (or (getf status :failures) (/= 1 derived))
            (error "forward step at N=~D reached ~D derived, status ~S"
                   n derived status)))
        (pu-median times)))))

(defun bench-union-forward-step ()
  "GH #509: a forward step for a rule whose head drops the object, so
one base tuple has N derivations.  UNION-STEP-MERGING-N is the step in
a temporal family, where it re-derives the whole tuple; UNION-STEP-FLAT-N
the same step into a non-temporal family, where it reconciles by delta.
N is 1, 10 and 100; each figure is the median of five commits."
  (dolist (n '(1 10 100))
    (record (format nil "union-step-flat-~D" n)
            :ms (float-3 (pu-forward-step-ms n nil)))
    (record (format nil "union-step-merging-~D" n)
            :ms (float-3 (pu-forward-step-ms n t)))))

;;;; A full pass and a forward step against closed history (#509): the
;;;; union bench's store, 100 open deployments and N that ended in 2021.
;;;; Before unit 3 a full pass reads every ended deployment; after, a
;;;; plain pass reads only what holds now.  Reported, not gated: the
;;;; numbers go to #509.

(defparameter +ps-start+ (pu-ts 2020 1 1))
(defparameter +ps-old-end+ (pu-ts 2021 5 31))
(defparameter +ps-close+ (pu-ts 2021 6 30))

(defun ps-app-key (i)
  "App I's key: APP-000, ..."
  (format nil "app-~3,'0D" i))

(defun ps-old-key (i)
  "Old app I's key: OLD-00000, ..."
  (format nil "old-~5,'0D" i))

(defun ps-open-extent ()
  "An extent from +PS-START+ with no known end."
  (graph-db.spacetime:make-interval
   (graph-db.spacetime:exact-bound +ps-start+)
   (graph-db.spacetime:unknown-bound)))

(defun ps-old-extent ()
  "An extent over [+PS-START+, +PS-OLD-END+]."
  (graph-db.spacetime:make-interval
   (graph-db.spacetime:exact-bound +ps-start+)
   (graph-db.spacetime:exact-bound +ps-old-end+)))

(defun ps-write-deployment (g key extent host)
  "One \"deployed-on\" claim for KEY over EXTENT onto HOST, in the
current transaction.  => the claim."
  (make-pu-claim-binary
   :graph g
   :subject-namespace :app
   :subject-key key
   :relation "deployed-on"
   :object-namespace :host
   :object-key host
   :producer "perf" :standing :observed
   :extent extent))

(defun ps-seed (g n)
  "100 open apps' deployments and N ended apps' deployments.
=> a vector of the 100 open deployment ids, in app order."
  (let ((ids (make-array 100)))
    (graph-db:with-transaction ((graph-db::transaction-manager g))
      (dotimes (i 100)
        (setf (aref ids i)
              (graph-db:id
               (ps-write-deployment g (ps-app-key i) (ps-open-extent)
                                    (format nil "h~3,'0D" i))))))
    (let ((i 0))
      (loop while (< i n) do
        (graph-db:with-transaction ((graph-db::transaction-manager g))
          (dotimes (k (min 500 (- n i)))
            (ps-write-deployment g (ps-old-key i) (ps-old-extent)
                                 (format nil "h~5,'0D" i))
            (incf i)))))
    ids))

(defun ps-make-up-rule (g)
  "Store the union bench's \"up\" rule as \"seq-up\" in G."
  (graph-db:with-transaction ((graph-db::transaction-manager g))
    (graph-db.rules:make-rule
     :graph g :name "seq-up" :version "1" :family "pu-claim"
     :head "(claim ?c pu-claim \"app\" ?a \"up\" nil nil)"
     :body (concatenate
            'string
            "(claim ?p pu-claim \"app\" ?a \"deployed-on\" \"host\" ?h) "
            "(claim-current ?p)"))))

(defun ps-run-rule-ms (g rule)
  "One RUN-RULE of RULE.  => wall milliseconds; signal on a refusal."
  (let ((start (get-internal-real-time))
        (report (graph-db.rules:run-rule g rule)))
    (when (eq (graph-db.rules:rule-report-outcome report) :refused)
      (error "run-rule refused: ~S"
             (graph-db.rules:rule-report-refusals report)))
    (/ (* 1000 (- (get-internal-real-time) start))
       (float internal-time-units-per-second 1.0d0))))

(defun ps-check-standing (g n)
  "Error unless rule \"seq-up\" holds a claim for each of the 100 open
apps: a pass that reads the present derives those and no ended one."
  (let ((standing (length (graph-db.spacetime:claims-by-producer
                           g 'pu-claim "rule/seq-up"))))
    (unless (<= 100 standing (+ n 100))
      (error "N=~D: ~D claims of rule/seq-up, wanted 100 to ~D"
             n standing (+ n 100)))))

(defun ps-full-and-again-ms (n)
  "A fresh store with 100 open and N ended deployments, one RUN-RULE
from scratch and the same call again.  => (values full-ms again-ms)."
  (with-perf-union-graph (g)
    (ps-seed g n)
    (let ((rule (ps-make-up-rule g))
          (graph-db.rules::*rules-max-solutions*
            (max 1000 (* 2 (+ n 100))))
          (graph-db::*query-default-max-inferences*
            (max 10000 (* 100 (+ n 100))))
          (graph-db::*query-default-timeout* 600))
      (let ((full (ps-run-rule-ms g rule)))
        (ps-check-standing g n)
        (let ((again (ps-run-rule-ms g rule)))
          (ps-check-standing g n)
          (values full again))))))

(defun ps-close-deployment (g id)
  "Close deployment ID at +PS-CLOSE+, as PV-CLOSE-CLAIM closes one."
  (let* ((c (lookup-vertex id :graph g))
         (start (graph-db.spacetime:extent-start
                 (graph-db.spacetime:claim-extent c)))
         (k (copy c)))
    (setf (graph-db.spacetime:claim-extent k)
          (graph-db.spacetime:make-interval
           start
           (graph-db.spacetime:exact-bound +ps-close+)))
    (save k)))

(defun ps-close-ms (g id)
  "Close deployment ID in its own transaction.  => the wall
milliseconds of the commit, its forward step included."
  (let ((start (get-internal-real-time)))
    (graph-db:with-transaction ((graph-db::transaction-manager g))
      (ps-close-deployment g id))
    (/ (* 1000 (- (get-internal-real-time) start))
       (float internal-time-units-per-second 1.0d0))))

(defun ps-check-forward (g n)
  "Error on a forward failure, or unless rule \"seq-up\" stands
(PS-CHECK-STANDING)."
  (let ((status (graph-db.rules:forward-rules-status g)))
    (when (getf status :failures)
      (error "forward step at N=~D failed: ~S" n status)))
  (ps-check-standing g n))

(defun ps-step-ms (n)
  "A fresh store at its fixpoint with 100 open and N ended deployments;
close five open deployments in turn, each in one commit with its
forward step.  => the median milliseconds."
  (with-perf-union-graph (g)
    (let ((ids (ps-seed g n)))
      (ps-make-up-rule g)
      (let ((graph-db.rules::*rules-max-solutions*
              (max 1000 (* 2 (+ n 100))))
            (graph-db::*query-default-max-inferences*
              (max 10000 (* 100 (+ n 100))))
            (graph-db::*query-default-timeout* 600))
        (graph-db.rules:enable-forward-rules g))
      (ps-check-forward g n)
      ;; One untimed close first, so a first-use cost does not dilute
      ;; the steps measured.
      (ps-close-ms g (aref ids 99))
      (let ((times (loop for i below 5
                         collect (ps-close-ms g (aref ids i)))))
        (ps-check-forward g n)
        (pu-median times)))))

(defun bench-sequenced-full-pass ()
  "GH #509: one RUN-RULE over 100 open apps and N that ended in 2021,
from scratch and again.  SEQ-FULL-N and SEQ-AGAIN-N are the medians of
five fresh stores' first and second runs, in milliseconds.  Before unit
3 the pass evaluates the body as written, so every run reads the ended
deployments; N is 0, 1,000 and 10,000."
  (dolist (n '(0 1000 10000))
    (let ((full '()) (again '()))
      (loop repeat 5 do
        (multiple-value-bind (f a) (ps-full-and-again-ms n)
          (push f full)
          (push a again)))
      (record (format nil "seq-full-~D" n)
              :ms (float-3 (pu-median full)))
      (record (format nil "seq-again-~D" n)
              :ms (float-3 (pu-median again))))))

(defun bench-sequenced-forward-step ()
  "GH #509: with forward mode on, one commit closing an open deployment
at +PS-CLOSE+ and its step.  SEQ-STEP-N is the median of five closes on
one store, in milliseconds; N is 0, 1,000 and 10,000."
  (dolist (n '(0 1000 10000))
    (record (format nil "seq-step-~D" n)
            :ms (float-3 (ps-step-ms n)))))

;;;; A rule blocked by a not over a claim (#509): the sequenced bench's
;;;; store and shape, its body carrying (not (claim ...)).  Before unit
;;;; 4 the forward step falls back to a full pass; after, a blocker's
;;;; change picks the tuples it can block.  Reported, not gated: the
;;;; numbers go to #509.

(defun pn-make-rule (g)
  "Store the union bench's \"up\" rule as \"not-up\", blocked by a
paused claim, in G."
  (graph-db:with-transaction ((graph-db::transaction-manager g))
    (graph-db.rules:make-rule
     :graph g :name "not-up" :version "1" :family "pu-claim"
     :head "(claim ?c pu-claim \"app\" ?a \"up\" nil nil)"
     :body (concatenate
            'string
            "(claim ?p pu-claim \"app\" ?a \"deployed-on\" \"host\" ?h) "
            "(claim-current ?p) "
            "(not (claim ?m pu-claim \"app\" ?a \"paused\" nil nil))"))))

(defun pn-check-standing (g n)
  "Error unless rule \"not-up\" holds between 99 and N + 110 claims of
pu-claim: room for the unblocked apps and a cut period's pieces."
  (let ((standing (length (graph-db.spacetime:claims-by-producer
                           g 'pu-claim "rule/not-up"))))
    (unless (<= 99 standing (+ n 110))
      (error "N=~D: ~D claims of rule/not-up, wanted 99 to ~D"
             n standing (+ n 110)))))

(defun pn-full-and-again-ms (n)
  "A fresh store with 100 open and N ended deployments, one RUN-RULE
of the blocked rule from scratch and the same call again.
=> (values full-ms again-ms)."
  (with-perf-union-graph (g)
    (ps-seed g n)
    (let ((rule (pn-make-rule g))
          (graph-db.rules::*rules-max-solutions*
            (max 1000 (* 2 (+ n 100))))
          (graph-db::*query-default-max-inferences*
            (max 10000 (* 100 (+ n 100))))
          (graph-db::*query-default-timeout* 600))
      (let ((full (ps-run-rule-ms g rule)))
        (pn-check-standing g n)
        (let ((again (ps-run-rule-ms g rule)))
          (pn-check-standing g n)
          (values full again))))))

(defun pn-pause-ms (g i)
  "Write app I's \"paused\" claim over March 2020 in its own
transaction.  => the wall milliseconds of the commit, its forward step
included."
  (let ((start (get-internal-real-time)))
    (graph-db:with-transaction ((graph-db::transaction-manager g))
      (make-pu-claim-unary
       :graph g
       :subject-namespace :app
       :subject-key (ps-app-key i)
       :relation "paused"
       :producer "perf" :standing :observed
       :extent (graph-db.spacetime:make-interval
                (graph-db.spacetime:exact-bound (pu-ts 2020 3 1))
                (graph-db.spacetime:exact-bound (pu-ts 2020 3 31)))))
    (/ (* 1000 (- (get-internal-real-time) start))
       (float internal-time-units-per-second 1.0d0))))

(defun pn-step-ms (n)
  "A fresh store at its fixpoint with 100 open and N ended deployments
and the blocked rule; add six open apps' paused claims in turn, each
in one commit with its forward step.  => the median milliseconds of
the five after the first."
  (with-perf-union-graph (g)
    (ps-seed g n)
    (pn-make-rule g)
    (let ((graph-db.rules::*rules-max-solutions*
            (max 1000 (* 2 (+ n 100))))
          (graph-db::*query-default-max-inferences*
            (max 10000 (* 100 (+ n 100))))
          (graph-db::*query-default-timeout* 600))
      (graph-db.rules:enable-forward-rules g))
    (flet ((check ()
             (let ((status (graph-db.rules:forward-rules-status g)))
               (when (getf status :failures)
                 (error "forward step at N=~D failed: ~S" n status)))
             (pn-check-standing g n)))
      (check)
      ;; One untimed pause first, so a first-use cost does not dilute
      ;; the steps measured.
      (pn-pause-ms g 99)
      (let ((times (loop for i below 5 collect (pn-pause-ms g i))))
        (check)
        (pu-median times)))))

(defun bench-blocked-full-pass ()
  "GH #509: one RUN-RULE of a rule blocked by a not over a claim, over
100 open apps and N that ended in 2021, from scratch and again.
NOT-FULL-N and NOT-AGAIN-N are the medians of five fresh stores' first
and second runs, in milliseconds; N is 0, 1,000 and 10,000."
  (dolist (n '(0 1000 10000))
    (let ((full '()) (again '()))
      (loop repeat 5 do
        (multiple-value-bind (f a) (pn-full-and-again-ms n)
          (push f full)
          (push a again)))
      (record (format nil "not-full-~D" n)
              :ms (float-3 (pu-median full)))
      (record (format nil "not-again-~D" n)
              :ms (float-3 (pu-median again))))))

(defun bench-blocked-forward-step ()
  "GH #509: with forward mode on, one commit writing a blocker for an
open app and its step.  NOT-STEP-N is the median of five on one
store, in milliseconds; N is 0, 1,000 and 10,000."
  (dolist (n '(0 1000 10000))
    (record (format nil "not-step-~D" n)
            :ms (float-3 (pn-step-ms n)))))

;;;; The validity route's before case (#499): a page of claims valid at
;;;; an instant against the closed history filed ahead of them, and the
;;;; write cost of a claim and of a validity close.  Own graph name and
;;;; own schema, as above.  Reported, not gated: the numbers go to #499.

(defparameter *perf-validity-graph-name* :graph-db-perf-validity)

(eval-when (:load-toplevel :execute)
  (setf (gethash *perf-validity-graph-name* *schema-node-metadata*) nil))

(graph-db.spacetime:def-claim-classes pv-claim :graph-db-perf-validity
  :temporal t)

(defmacro with-perf-validity-graph ((g) &body body)
  "A fresh on-disk graph holding temporal PV-CLAIM claims."
  (let ((d (gensym "DIR")))
    `(with-temp-directory (,d)
       (let ((,g (make-graph *perf-validity-graph-name* (namestring ,d)
                             :buffer-pool-size 4000)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defun pv-ts (year month day hour min sec nsec)
  "A UTC timestamp at nanosecond precision."
  (local-time:encode-timestamp nsec sec min hour day month year
                               :timezone local-time:+utc-zone+))

;; CLOSED's claims run from START to one nanosecond before CLOSE; the
;; page's T is after every close.
(defparameter +pv-start+ (pv-ts 2020 1 1 0 0 0 0))
(defparameter +pv-close+ (pv-ts 2021 6 1 0 0 0 0))
(defparameter +pv-close-end+ (pv-ts 2021 5 31 23 59 59 999999999))
(defparameter +pv-at+ (pv-ts 2022 1 1 0 0 0 0))

(defun pv-instant-string (ts)
  "TS as RFC 3339 UTC with nanoseconds, the spelling CLAIM-VALID-AT
reads."
  (local-time:format-timestring
   nil ts
   :format '((:year 4) #\- (:month 2) #\- (:day 2) #\T
             (:hour 2) #\: (:min 2) #\: (:sec 2) #\. (:nsec 9) #\Z)
   :timezone local-time:+utc-zone+))

(defun pv-closed-key (i) (format nil "a~5,'0D" i))
(defun pv-open-key (i) (format nil "b~5,'0D" i))

(defun pv-open-extent ()
  "An extent starting at +PV-START+ with no known end."
  (graph-db.spacetime:make-interval
   (graph-db.spacetime:exact-bound +pv-start+)
   (graph-db.spacetime:unknown-bound)))

(defun pv-insert-claims (g n key-function &optional (batch 500))
  "N binary PV-CLAIM claims with an open validity extent, keys from
KEY-FUNCTION, in transactions of BATCH.  => their ids in key order."
  (let ((ids (make-array n)) (i 0))
    (loop while (< i n) do
      (graph-db:with-transaction ()
        (dotimes (k (min batch (- n i)))
          (let ((c (make-pv-claim-binary
                    :graph g
                    :subject-namespace :pv-things
                    :subject-key (funcall key-function i)
                    :relation "rel"
                    :object-namespace :pv-things
                    :object-key "o"
                    :producer "perf" :standing :observed
                    :extent (pv-open-extent))))
            (setf (aref ids i) (graph-db:id c)))
          (incf i))))
    ids))

(defun pv-close-claim (g id)
  "Close one claim the way an absence closes it: COPY, set its extent to
[its start, one nanosecond before +PV-CLOSE+], SAVE."
  (let* ((c (lookup-vertex id :graph g))
         (start (graph-db.spacetime:extent-start
                 (graph-db.spacetime:claim-extent c)))
         (k (copy c)))
    (setf (graph-db.spacetime:claim-extent k)
          (graph-db.spacetime:make-interval
           start
           (graph-db.spacetime:exact-bound +pv-close-end+)))
    (save k)))

(defun pv-close-claims (g ids)
  "Close every claim in IDS in batches of 500.  => the number closed."
  (let ((i 0) (n (length ids)))
    (loop while (< i n) do
      (graph-db:with-transaction ()
        (dotimes (k (min 500 (- n i)))
          (pv-close-claim g (aref ids i))
          (incf i))))
    n))

(defun pv-add-absences (g n)
  "N unary claims, one per closed key, whose extent is the close
instant -- the absence that closes each key."
  (let ((i 0))
    (loop while (< i n) do
      (graph-db:with-transaction ()
        (dotimes (k (min 500 (- n i)))
          (make-pv-claim-unary
           :graph g
           :subject-namespace :pv-things
           :subject-key (pv-closed-key i)
           :relation "rel"
           :producer "perf" :standing :observed
           :extent (graph-db.spacetime:make-instant
                    (graph-db.spacetime:exact-bound +pv-close+)))
          (incf i))))))

(defun pv-seed (g closed open)
  "CLOSED claims whose validity is closed ahead of OPEN still-open ones:
keys A00000.. then B00000.., one relation and producer.  Each closed
claim is closed by a unary claim on its key at the close instant, as an
absence closes it."
  (let ((ids (pv-insert-claims g closed #'pv-closed-key)))
    (pv-close-claims g ids)
    (pv-add-absences g closed))
  (pv-insert-claims g open #'pv-open-key))

(defun pv-page-text ()
  "The issue's page: the claim goal, then its currency and validity
filters, at +PV-AT+."
  (format nil "(claim ?c pv-claim \"pv-things\" ?k \"rel\" ?ons ?o) ~
(claim-current ?c) (claim-valid-at ?c ~S)"
          (pv-instant-string +pv-at+)))

(defun pv-page-answers-p (g text budget)
  "True when TEXT's 50-row page answers within BUDGET inferences."
  (handler-case
      (progn (graph-db.query:run-guarded-prolog
              text g :limit 50 :max-inferences budget)
             t)
    (graph-db:prolog-resource-error () nil)))

(defun pv-least-budget (g text &key (low 10) (high 50000000))
  "The least inference budget within 1% or 20 of which TEXT's page
answers, bisected between LOW and HIGH."
  (unless (pv-page-answers-p g text high)
    (error "valid-at page does not answer within ~D inferences" high))
  (loop while (> (- high low) (max 20 (floor high 100)))
        do (let ((mid (floor (+ low high) 2)))
             (if (pv-page-answers-p g text mid)
                 (setf high mid)
                 (setf low mid))))
  high)

(defun bench-valid-at-page ()
  "GH #499: a 50-row page of claims current and valid at +PV-AT+, over
CLOSED closed keys ahead of 600 open ones -- CLOSED 0, then (SCALE
3000) and (SCALE 30000).  VALID-AT-PAGE-BUDGET-<N> is the least
inference budget that answers, VALID-AT-PAGE-SECONDS-<N> the wall
seconds at 50,000,000, and VALID-AT-PAGE-BUDGET-RATIO the largest N's
budget over N = 0's.  Before the validity route (#499) the page reads
every closed claim ahead of it, so the budget grows with N."
  (let* ((ns (list 0 (scale 3000) (scale 30000)))
         (open 600)
         (graph-db::*query-default-timeout* 600)
         (budgets '()))
    (dolist (n ns)
      (with-perf-validity-graph (g)
        (pv-seed g n open)
        (let* ((text (pv-page-text))
               (budget (pv-least-budget g text)))
          (push (cons n budget) budgets)
          (record (format nil "valid-at-page-budget-~D" n)
                  :inferences budget)
          (timed-seconds ((format nil "valid-at-page-seconds-~D" n))
            (graph-db.query:run-guarded-prolog
             text g :limit 50 :max-inferences 50000000)))))
    (record "valid-at-page-budget-ratio"
            :ratio (float-3 (/ (cdr (assoc (car (last ns)) budgets))
                               (cdr (assoc 0 budgets)))))))

(defun pv-page-ms (g text &key (runs 10))
  "Mean wall milliseconds of TEXT's 50-row guarded page over RUNS runs,
after one untimed run."
  (flet ((page ()
           (graph-db.query:run-guarded-prolog
            text g :limit 50 :max-inferences 50000000)))
    (page)
    (let ((t0 (get-internal-real-time)))
      (dotimes (i runs) (page))
      (float-3 (/ (* 1000 (- (get-internal-real-time) t0))
                  internal-time-units-per-second runs)))))

(defun pv-unfused-text ()
  "PV-PAGE-TEXT with (TRUE) before its filters, so they do not fuse:
the vocabulary route today's text takes."
  (let* ((text (pv-page-text))
         (p (search " (claim-current" text)))
    (concatenate 'string (subseq text 0 p) " (true)" (subseq text p))))

(defun bench-valid-at-open ()
  "GH #499: the same 50-row page over OPEN open keys and no history --
600, (SCALE 6000) and (SCALE 30000).  VALID-AT-OPEN-MS-<N> is the fused
page, VALID-AT-OPEN-UNFUSED-MS-<N> the unfused one, and
VALID-AT-OPEN-RATIO the largest N's fused over unfused.  The route
reads the whole open bucket (design, \"Calls I made\"; GH #500)."
  (let ((ns (list 600 (scale 6000) (scale 30000)))
        (graph-db::*query-default-timeout* 600)
        (last nil))
    (dolist (n ns)
      (with-perf-validity-graph (g)
        (pv-seed g 0 n)
        (let ((fused (pv-page-ms g (pv-page-text)))
              (unfused (pv-page-ms g (pv-unfused-text))))
          (setf last (cons fused unfused))
          (record (format nil "valid-at-open-ms-~D" n) :ms fused)
          (record (format nil "valid-at-open-unfused-ms-~D" n)
                  :ms unfused))))
    (record "valid-at-open-ratio"
            :ratio (float-3 (/ (car last) (max (cdr last) 0.001))))))

(defun bench-claim-writes ()
  "GH #499: (SCALE 20000) binary claims written in batches of 500, then
the same claims closed as PV-SEED closes them -- the write and close
costs spec §6 compares with and without the validity index.
CLAIM-WRITES-PER-SECOND and CLAIM-CLOSES-PER-SECOND report both."
  (let ((n (scale 20000)))
    (with-perf-validity-graph (g)
      (let ((ids nil))
        (timed-ops ("claim-writes-per-second" n)
          (setf ids (pv-insert-claims g n #'pv-closed-key)))
        (timed-ops ("claim-closes-per-second" n)
          (pv-close-claims g ids))))))

(defun pv-retract-claims (g ids)
  "Retract every claim in IDS, one transaction each: an update that
moves each count's CURRENT and leaves its ALL."
  (loop for id across ids
        do (graph-db.spacetime:retract-claim
            (lookup-vertex id :graph g))))

(defun bench-count-commits ()
  "GH #521: what a commit costs on a claim family, whose three count
declarations every claim write adjusts.  (SCALE 20000) claims one to
a transaction, the same claims retracted one to a transaction, then
(SCALE 100000) more in transactions of 1,000.  The before and after
of the count journal (the 2026-12-03 count-replay design, section 4)."
  (let ((singles (scale 20000))
        (bulk (scale 100000)))
    (with-perf-validity-graph (g)
      (let ((ids nil))
        (timed-ops ("count-single-claim-commits-per-second" singles)
          (setf ids (pv-insert-claims g singles #'pv-closed-key 1)))
        (timed-ops ("count-single-retracts-per-second" singles)
          (pv-retract-claims g ids))
        (timed-ops ("count-claims-per-second-in-1000s" bulk)
          (pv-insert-claims g bulk #'pv-open-key 1000))))))

(defun bench-count-rebuild ()
  "GH #538: REBUILD-COUNT-INDEXES over a claim family of (SCALE 100000
20000) binary claims with distinct keys: three declarations on two
owners, one a subclass of the other, as a recovery that scans finds
them.  Not in RUN-PERF; docs/perf-baselines.md has the figures."
  (let ((n (scale 100000 20000)))
    (with-perf-validity-graph (g)
      (pv-insert-claims g n #'pv-open-key 1000)
      (timed-seconds ("count-rebuild-seconds")
        (graph-db::rebuild-count-indexes g)))))

;;;; The first compile of a forward rule against its body's length
;;;; (#505): the cost of the drain that first compiles a stored rule,
;;;; per number of goals.  The forward bench's graph and schema; not in
;;;; RUN-PERF (it empties the query cache).  Reported, not gated: the
;;;; numbers go to #505.

(defun pc-cell (x y) (format nil "c~D~D" x y))

(defun pc-seed-grid (g side)
  "A SIDE by SIDE grid of cells under :PF-THINGS: one binary
\"adjacent\" claim each way between neighbours."
  (graph-db:with-transaction ((graph-db::transaction-manager g))
    (dotimes (x side)
      (dotimes (y side)
        (loop for (dx dy) in '((1 0) (-1 0) (0 1) (0 -1))
              for nx = (+ x dx) for ny = (+ y dy)
              when (and (< -1 nx side) (< -1 ny side))
                do (make-pf-claim-binary
                    :graph g :subject-namespace :pf-things
                    :subject-key (pc-cell x y) :relation "adjacent"
                    :object-namespace :pf-things
                    :object-key (pc-cell nx ny)
                    :producer "perf" :standing :observed))))))

(defun pc-body (goals)
  "A rule body of GOALS goals, 2, 4, 6 or 8: a unary claim on ?k per
channel (one for 2 goals, else two), then binary \"adjacent\" claims
out of ?k (one for 2 goals, else two in a chain); 6 adds CLAIM-CURRENT
after each unary claim and 8 CLAIM-STANDING as well."
  (flet ((unary (var rel)
           (format nil "(claim ~A pf-claim \"pf-things\" ?k ~S nil nil)~A~A"
                   var rel
                   (if (>= goals 6)
                       (format nil " (claim-current ~A)" var)
                       "")
                   (if (>= goals 8)
                       (format nil " (claim-standing ~A ~As)" var var)
                       "")))
         (binary (var from to)
           (format nil "(claim ~A pf-claim \"pf-things\" ~A \"adjacent\" ~
\"pf-things\" ~A)" var from to)))
    (format nil "~{~A~^ ~}"
            (if (= goals 2)
                (list (unary "?b" "breeze") (binary "?a" "?k" "?n"))
                (list (unary "?b" "breeze") (unary "?s" "stench")
                      (binary "?a" "?k" "?n")
                      (binary "?a2" "?n" "?m"))))))

(defun pc-first-compile (goals)
  "A 4 by 4 grid under ENABLE-FORWARD-RULES :DRAIN :CALLER and an empty
query cache; then a rule of GOALS goals is committed, one cell's two
channel claims are written, each in its own commit, and the queue is
drained.  => seconds and bytes consed from the rule's commit to the end
of that drain."
  (with-perf-forward-graph (g)
    (pc-seed-grid g 4)
    (let ((graph-db::*query-default-max-inferences* 1000000)
          (graph-db::*query-default-timeout* 600))
      (graph-db.rules:enable-forward-rules g :drain :caller)
      (graph-db:clear-query-cache)
      (let ((start (get-internal-real-time))
            (bytes #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0))
        (graph-db:with-transaction ((graph-db::transaction-manager g))
          (graph-db.rules:make-rule
           :graph g :name (format nil "pc-~D" goals) :version "1"
           :family "pf-claim"
           :head "(claim ?c pf-claim \"pf-things\" ?n \"flagged\" nil nil)"
           :body (pc-body goals)))
        (dolist (rel '("breeze" "stench"))
          (graph-db:with-transaction ((graph-db::transaction-manager g))
            (make-pf-claim-unary :graph g :subject-namespace :pf-things
                                 :subject-key (pc-cell 1 1) :relation rel
                                 :producer "perf" :standing :observed)))
        (graph-db.rules:forward-step g)
        (let ((seconds (/ (- (get-internal-real-time) start)
                          (float internal-time-units-per-second)))
              (consed (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 bytes))
              (status (graph-db.rules:forward-rules-status g))
              (flagged (graph-db.spacetime:claims-by-producer
                        g 'pf-claim (format nil "rule/pc-~D" goals)))
              (compiles (getf (graph-db:query-cache-stats) :compiles)))
          ;; A drain that failed, derived nothing or compiled nothing
          ;; measured something else.
          (when (or (getf status :failures) (null flagged)
                    (zerop compiles))
            (error "first compile at ~D goals: ~D derived, ~D compiles, ~
status ~S" goals (length flagged) compiles status))
          (values seconds consed))))))

(defun bench-rule-first-compile (&key (goals '(2 4 6 8)))
  "GH #505: RULE-FIRST-COMPILE-<N> is the seconds and megabytes consed
by the drain that first compiles a forward rule of N goals.  Before the
fix both doubled with each goal and 8 goals exhausted a 4 GB heap."
  (dolist (n goals)
    (multiple-value-bind (seconds consed) (pc-first-compile n)
      (record (format nil "rule-first-compile-~D" n)
              :seconds (float-3 seconds)
              :mb (round consed 1048576)))))
