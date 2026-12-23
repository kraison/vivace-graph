;;;; rules/run.lisp -- derive, reconcile, record provenance, report
;;;; (spec §7-§9, GH #331).  Like compile.lisp this cold-compiles with
;;;; forward references: RULE's accessors and DERIVATION's constructor
;;;; are made per store by DEF-RULES-SCHEMA (schema.lisp).

(in-package #:graph-db.rules)

(defvar *rules-max-inferences* nil
  "Inference budget for one RUN-RULE, or NIL for the DSL's
*QUERY-DEFAULT-MAX-INFERENCES* (spec §7).  Effectively NIL on both this
and *RULES-TIMEOUT* is an operator error, not a report (ruling P4).")

(defvar *rules-timeout* nil
  "Wall-clock seconds for one RUN-RULE's body, or NIL for the DSL's
*QUERY-DEFAULT-TIMEOUT*.")

(defvar *rules-max-solutions* 100000
  "Solutions one RUN-RULE may collect before it is refused rather than
silently truncated.")

(defvar *rules-max-rounds* 1000
  "Rounds a recursive stratum may run before it is refused naming the
count -- a guard on the delta logic, not a budget (GH #333).")

(defvar *rules-naive-rounds* nil
  "True to re-evaluate every rule in full each round instead of the
delta variants: the test reference for the semi-naive answer.")

(defvar *merging-suspended* nil
  "True while a recursive stratum runs: no rule merges there
(derived-validity design, non-goals).")

(defvar *history-pass* nil
  "True while a :HISTORY pass runs: the threshold scheduler then reads
every match, not the present's (derived validity §8.3).")

(define-condition rule-run-refusal (error)
  ((tag :initarg :tag :reader rule-run-refusal-tag)
   (text :initarg :text :reader rule-run-refusal-text))
  (:report (lambda (c s)
             (format s "~A: ~A" (rule-run-refusal-tag c)
                     (rule-run-refusal-text c))))
  (:documentation "RUN-RULE's own refusal, caught by RUN-RULE itself and
turned into a report entry; never escapes."))

(defvar *forward-changes* :off
  "A list while RUN-FORWARD-STRATA runs a stratum: every (claim .
weight) the rounds and the reconcile changed -- +1 constructed or
re-opened, -1 retracted -- pushed here, the next strata's delta
(forward-rules design §4.3).  :OFF outside forward evaluation.")

(defvar *forward-hook-suppressed* nil
  "Bound T around a commit forward evaluation itself makes, so the
post-commit hook does not queue that commit's writes again
(rules/forward.lisp).")

(defvar *threshold-scheduler* nil
  "A function of (GRAPH COMPILED-RULES DELTA), set by thresholds.lisp:
schedules the threshold timers the rules' current matches ask for,
DELTA restricting the matches to a step's or NIL for every match.
Called at the end of RUN-RULES and after each stratum a forward step
ran.")

(defvar *agenda-runner* nil
  "A function of (GRAPH COMPILED-RULES CHANGES), set by
productions.lisp: fires the actions for the FIRING claims a step
changed, CHANGES in arrival order (forward-rules design §7).")

(defvar *agenda-production* nil
  "The COMPILED-RULE of the production whose action is running, so the
post-commit hook can check its writes against the declared ones.")

(defun %schedule (graph compiled-rules delta)
  (when *threshold-scheduler*
    (funcall *threshold-scheduler* graph compiled-rules delta)))

(defun %note-change (claim weight)
  "CLAIM changed by WEIGHT, recorded for RUN-FORWARD-STRATA when it is
listening."
  (when (listp *forward-changes*)
    (push (cons claim weight) *forward-changes*)))

(defun %reset-changes ()
  "Forget the changes noted so far: called at the top of every
transaction thunk CALL-WITH-TRANSACTION may re-run on a
VALIDATION-CONFLICT, so an aborted attempt's uncommitted claims never
reach a later stratum or the agenda (final review, finding 2)."
  (when (listp *forward-changes*)
    (setf *forward-changes* '())))

(defun %call-collecting-changes (fn)
  "FN under a fresh change list: (VALUES FN's-value CHANGES), CHANGES
in arrival order.  One retried unit of work per call, so %RESET-CHANGES
inside FN cannot discard a neighbour's changes."
  (let ((*forward-changes* '()))
    (let ((value (funcall fn)))
      (values value (reverse *forward-changes*)))))

(defun %note-changes (changes)
  (dolist (ch changes) (%note-change (car ch) (cdr ch))))

(defstruct (rule-report (:constructor %make-rule-report))
  "What one RUN-RULE did (spec §7).  OUTCOME is :DERIVED or :REFUSED.
DERIVED counts claims constructed this run, KEPT the previous
derivation's claims whose identity was derived again (ruling P10),
SWEPT the ones that were not and are now deleted.  On :REFUSED, all
three are 0 when the transaction unwound (single-store, or a
non-recursive rule) and the previous derivation stands; on the
cross-store recursive path, earlier rounds may already have committed,
so DERIVED counts what they wrote and ROUNDS names how many, while
KEPT and SWEPT stay 0 -- the fixpoint reconcile that would set them is
itself inside the transaction that unwound (GH #333, I3).
REFUSALS is a list of (TAG . TEXT): TAG a claim family name for a commit
refusal, else :RULE (compile, effects, ill-typed head), :BUDGET (the
rails) or :SOLUTIONS (the cap).  INFERENCES is the count at the last
solution; ELAPSED is seconds.  ROUNDS is the fixpoint rounds a
recursive stratum ran (1 otherwise), STRATUM the names it ran with
(GH #333).  PATH is NIL from RUN-RULE and RUN-RULES, and from a forward
step :FORWARD, :TARGETED or :FULL (forward-rules design §4.2).
CONDITION is the condition caught behind a :REFUSED outcome, or NIL --
a PROLOG-COST-UNBOUNDED-ERROR tells a cost-unbounded goal from a
budget overrun, both tagged :BUDGET (#468).  RECORDS is the
DERIVED-FROM records RETIRE-RULE retracted behind its :RETIRED outcome,
SWEPT then the claims (#477); 0 on every other path.  MADE counts the
things' nodes the rule made and committed (#649)."
  rule-name version (outcome :derived) (derived 0) (kept 0) (swept 0)
  (disjoint-premises 0) (refusals '()) (inferences 0) (elapsed 0)
  (rounds 1) (stratum '()) (path nil) (condition nil) (records 0)
  (made 0))

(defun %call-writing-conclusions (graph thunk)
  "THUNK's value from one transaction on GRAPH, with a memory of the
things it finds and makes (*THINGS*), new at each attempt.  The nodes
made count on their reports once they are committed.  Beaten to a thing
by another writer, it runs THUNK again, +THING-TRIES+ times in all: THUNK
repeats what it does, as under any transaction (GH #649)."
  (loop for try from 1
        do (let ((things nil))
             (handler-case
                 (let ((value (graph-db:with-transaction (:graph graph)
                                (let ((*things*
                                        (setf things (%make-things))))
                                  (funcall thunk)))))
                   (loop for (report) in (things-made things)
                         do (incf (rule-report-made report)))
                   (return value))
               (graph-db:unique-constraint-violation (c)
                 (unless (and (< try +thing-tries+)
                              (%lost-thing-p things c))
                   (error c)))))))

(defmacro %writing-conclusions ((graph) &body body)
  "Every transaction of a run that may construct a conclusion."
  `(%call-writing-conclusions ,graph (lambda () ,@body)))

(defun %budget-or-stopped (condition)
  "The refusal tag of a Prolog error that ended a run: :STOPPED for a
stop requested through the query's control (GH #519), else :BUDGET."
  (if (graph-db:query-stopped-p condition) :stopped :budget))

(defun rule-producer (rule)
  "The producer string RULE writes as: rule/NAME for a rule, given as
its spec or its name; production/NAME for a PRODUCTION-SPEC (forward-
rules design §7)."
  (cond ((production-spec-p rule)
         (format nil "production/~A" (rule-spec-name rule)))
        ((rule-spec-p rule) (format nil "rule/~A" (rule-spec-name rule)))
        (t (format nil "rule/~A" rule))))

(defun find-rule (graph name)
  "GRAPH's stored RULE record named NAME, or NIL -- a deleted record is
NIL, as FIND-PRODUCTION answers for productions (#516)."
  (let ((stored (and (%graph-declares-p graph 'rule)
                     (first (graph-db:index-lookup
                             graph 'rule '(name) name)))))
    (and stored (not (graph-db:deleted-p stored)) stored)))

(defun %resolve-rule (graph rule)
  "RULE as a RULE-SPEC: a record or spec passes through; a name finds the
stored rule, else the def-rule, else signals.  A spec is tested first so
the common path never names the RULE type, which is no type at all until
some store has run DEF-RULES-SCHEMA."
  (cond
    ((rule-spec-p rule) rule)
    ((let ((class (find-class 'production nil)))
       (and class (typep rule class)))
     (%production-spec-of-record rule))
    ((stringp rule)
     (let ((stored (find-rule graph rule)))
       (cond (stored (rule-spec-of stored))
             ((find-def-rule rule))
             ((or (%stored-production graph rule)
                  (find-def-production rule)))
             (t (error "No rule named ~S in ~(~S~) or the image."
                       rule (graph-db:graph-name graph))))))
    (t (rule-spec-of rule))))

;;; Evaluating the body

(declaim (notinline %solutions))

(defun %solutions (compiled graph report
                   &optional (goals (compiled-rule-goals compiled))
                             (vars (compiled-rule-vars compiled)))
  "Every solution of GOALS -- COMPILED's body by default, or a fixpoint
round's variant of it (%VARIANTS, GH #333) -- under RUN-QUERY-GOALS'
rails (spec §7.2, ruling P4): a list of rows aligned with
COMPILED-RULE-VARS.  SELECT's :SNAPSHOT inherits the open transaction
on the single-store path and the composed read snapshots on the
cross-store one (S3-P2).  Refuses past *RULES-MAX-SOLUTIONS*.  VARS,
the variables a row carries, is COMPILED's by default; the threshold
scheduler asks for others."
  (let ((max-inferences (or *rules-max-inferences*
                            graph-db::*query-default-max-inferences*))
        (timeout (or *rules-timeout* graph-db::*query-default-timeout*))
        (cap (1+ *rules-max-solutions*))
        (rows '()))
    (unless (or max-inferences timeout)
      (error "RUN-RULE needs a resource bound: *RULES-MAX-INFERENCES* ~
or *RULES-TIMEOUT*, or the DSL defaults they fall back to (spec §7, ~
ruling P4)."))
    (setf (rule-report-inferences report) 0)
    (let ((graph-db::*query-default-max-inferences* max-inferences)
          (graph-db::*query-default-timeout* timeout)
          (graph-db::*query-default-limit* cap))
      (graph-db::with-claim-files
        (graph-db::run-query-goals
         vars goals graph
         :limit cap :format :raw
         :callback (lambda (row)
                     (setf (rule-report-inferences report)
                           graph-db::*inference-count*)
                     (push row rows)))))
    (when (> (length rows) *rules-max-solutions*)
      (error 'rule-run-refusal :tag :solutions
             :text (format nil "more than ~D solutions"
                           *rules-max-solutions*)))
    (nreverse rows)))

(defun %term-value (term row vars)
  "TERM's value in this solution: a literal passes, a variable reads its
column, a THING-KEY-TERM is the key its parts spell."
  (cond ((%variable-p term) (nth (position term vars) row))
        ((thing-key-term-p term) (%thing-key-value term row vars))
        (t term)))

(defun %thing-key-value (term row vars)
  "The key TERM, a THING-KEY-TERM, spells in this solution (GH #649)."
  (let ((key (%join-thing-key
              (mapcar (lambda (part)
                        (%key (%term-value part row vars)
                              "a thing-key part, as any"))
                      (thing-key-term-parts term)))))
    (when (zerop (length key))
      (error 'rule-run-refusal :tag :rule
                               :text "thing-key spells an empty key"))
    key))

(defun %namespace (value what)
  "VALUE -- a keyword, or the wire string a CLAIM/7 goal bound -- as the
keyword a claim stores.  A string naming no keyword this image recorded
cannot come from a claim, so it is a refusal, not an intern."
  (cond ((keywordp value) value)
        ((graph-db::%namespace-keyword value))
        (t (error 'rule-run-refusal :tag :rule
                  :text (format nil "~A namespace ~S names no namespace ~
of this image" what value)))))

(defun %key (value what)
  "VALUE as a claim key: a string passes, an integer renders decimal, a
namespace is its wire name, which is what CLAIM/7 binds."
  (cond ((stringp value) value)
        ((integerp value) (format nil "~D" value))
        ((keywordp value) (graph-db::%keyword-string value))
        (t (error 'rule-run-refusal :tag :rule
                  :text (format nil "~A key must be a string, not ~S"
                                what value)))))

(defun %premise-extent (premises policy)
  "The validity extent a derived claim gets from PREMISES (spec §8):
(VALUES EXTENT DISJOINT-P).  Under :NONE nothing; under :PREMISES the
intersection of the premises that have one, NIL when none has, and
DISJOINT-P when they never held at once."
  (if (eq policy :none)
      (values nil nil)
      (let ((extents (remove nil (mapcar #'graph-db.spacetime:claim-extent
                                         premises))))
        (if (null extents)
            (values nil nil)
            (let ((acc (first extents)))
              (dolist (e (rest extents) (values acc nil))
                (setf acc (temporal-extent:extent-intersection
                           acc e :semantics :validity
                                 :standing :inferred))
                (when (null acc)
                  (return (values nil t)))))))))

(defun %threshold-bound (direction instant)
  "The validity a threshold adds (spec §5.2): from INSTANT on for a
gain, until it for a loss."
  (ecase direction
    (:gain (temporal-extent:make-interval
            (temporal-extent:exact-bound instant)
            (temporal-extent:unknown-bound)
            :semantics :validity :standing :inferred))
    (:loss (temporal-extent:make-interval
            (temporal-extent:unknown-bound)
            (temporal-extent:exact-bound instant)
            :semantics :validity :standing :inferred))))

(defun %solution-extent (compiled premises policy row vars)
  "%PREMISE-EXTENT, then each threshold's bound intersected in for a
temporal family under :PREMISES (spec §5.2): a gain's flip instant is
the validity start, a loss's the end.  (VALUES EXTENT DISJOINT-P)."
  ;; Derived validity §6: the stated period ignores premises and thresholds.
  (when (eq policy :stated)
    (let* ((stated-from
             (graph-db::%instant-arg
              (%term-value (compiled-rule-valid-from-var compiled)
                           row vars)))
           (stated-to
             (and (compiled-rule-valid-to-var compiled)
                  (graph-db::%instant-arg
                   (%term-value (compiled-rule-valid-to-var compiled)
                                row vars))))
           (stated-name (rule-spec-name (compiled-rule-spec compiled))))
      (unless stated-from
        (error 'rule-run-refusal :tag :rule
               :text (format nil "~A: valid-from is not an instant"
                             stated-name)))
      (when (and stated-to (local-time:timestamp< stated-to stated-from))
        (error 'rule-run-refusal :tag :rule
               :text (format nil "~A: valid-to is before valid-from"
                             stated-name)))
      (return-from %solution-extent
        (values
         (temporal-extent:make-interval
          (temporal-extent:exact-bound stated-from)
          (if stated-to
              (temporal-extent:exact-bound stated-to)
              (temporal-extent:unknown-bound))
          :semantics :validity :standing :inferred)
         nil))))
  (multiple-value-bind (extent disjoint-p) (%premise-extent premises policy)
    (if (or disjoint-p
            (eq policy :none)
            (null (compiled-rule-thresholds compiled))
            (not (graph-db.spacetime:claim-family-temporal-p
                  (compiled-rule-family compiled))))
        (values extent disjoint-p)
        (dolist (th (compiled-rule-thresholds compiled) (values extent nil))
          (let* ((at (graph-db::%instant-arg
                      (%term-value (sixth th) row vars)))
                 (bound (and at (%threshold-bound (second th) at))))
            (when bound
              (setf extent
                    (if extent
                        (temporal-extent:extent-intersection
                         extent bound :semantics :validity
                                      :standing :inferred)
                        bound))
              (when (null extent)
                (return (values nil t)))))))))

(defun %dedupe-key (family sns skey rel ons okey extent)
  "The derived claim's identity, as spec §7.3 collapses duplicates on:
the endpoints and relation, plus the extent START for a temporal family
-- what CLAIM-IDENTITY-KEY keys on, less the producer, which is constant
here.  The start alone, so two solutions differing only in extent kind
collapse (recon C5, ruling P11)."
  (list sns skey rel ons okey
        (and (graph-db.spacetime:claim-family-temporal-p family)
             extent
             (graph-db.spacetime:extent-sexp-start-key
              (graph-db.spacetime:extent->sexp extent)))))

(defun %existing-key (claim family)
  "An existing claim's dedupe key, the same shape %DEDUPE-KEY gives a
solution, so the two match by EQUAL."
  (let ((binary (typep claim (graph-db.spacetime:claim-family-object
                              family)))
        (sexp (graph-db.spacetime:claim-extent-sexp claim)))
    (list (graph-db.spacetime:claim-subject-namespace claim)
          (graph-db.spacetime:claim-subject-key claim)
          (graph-db.spacetime:claim-relation claim)
          (and binary (graph-db.spacetime:claim-object-namespace claim))
          (and binary (graph-db.spacetime:claim-object-key claim))
          (and (graph-db.spacetime:claim-family-temporal-p family)
               sexp
               (graph-db.spacetime:extent-sexp-start-key sexp)))))

(defun %constructor (family unary-p)
  "The MAKE-<CLASS> function of FAMILY's unary or binary class, interned
where that class is.  Built from SYMBOL-NAME, not FORMAT: ~A on a symbol
follows *PRINT-CASE*, so an operator who set it would send this to a
name nothing defines."
  (if (graph-db.spacetime:claim-family-link family)
      ;; A family with links: the relation says how the claim is
      ;; stored, a link relation as an edge (GH #630, design 5.3).
      (lambda (&rest args)
        (apply #'graph-db.spacetime:make-claim family args))
      (let ((class (if unary-p
                       (graph-db.spacetime:claim-family-unary family)
                       (graph-db.spacetime:claim-family-binary family))))
        (fdefinition (intern (concatenate 'string "MAKE-"
                                          (symbol-name class))
                             (symbol-package class))))))

(defun %extent-sexp-key (sexp)
  "SEXP with its timestamps rendered as EQUAL-comparable triples: a
LOCAL-TIME:TIMESTAMP is a CLOS object, so two equivalent stored extents
are EQUAL -- and EQUALP -- only when EQ (%TIMESTAMP-KEY's reason,
spacetime/claim.lisp)."
  (cond ((typep sexp 'local-time:timestamp)
         (graph-db.spacetime::%timestamp-key sexp))
        ((consp sexp) (cons (%extent-sexp-key (car sexp))
                            (%extent-sexp-key (cdr sexp))))
        (t sexp)))

(defun %extent-moved-p (claim extent)
  "EXTENT, what this run derives, is not the one CLAIM stores."
  (not (equal (%extent-sexp-key
               (and extent (graph-db.spacetime:extent->sexp extent)))
              (%extent-sexp-key
               (graph-db.spacetime:claim-extent-sexp claim)))))

(defun %refresh-kept (claim version extent &optional (method nil methodp))
  "CLAIM brought to the current derivation's VERSION, EXTENT and -- when
METHOD is supplied -- METHOD, and RE-OPENED if it was retracted, by ONE
copy and save when any differs; the saved copy, else CLAIM.  EXTENT is
what this run would derive, NIL under :EXTENT-POLICY :NONE and for a
DERIVED-FROM record.  A kept temporal claim's extent START cannot move
-- the dedupe key carries it -- but its END can, and a refreshed extent
can then overlap a sibling run, which %VALIDATE-EXTENT-DISJOINTNESS
refuses at commit like any other (#331, docs/rules.md).  The re-open is
D4 of the forward-rules design (§4.2): a derivation the rule supports
is believed, whoever retracted it; REGISTER-NODE re-opens the same way.
METHOD is refreshed rather than the record swept and rewritten, since a
sweep keeps the identity occupied (ruling P10, D4)."
  (let* ((extent-moved (%extent-moved-p claim extent))
         (version-moved
           (not (equal version
                       (graph-db.spacetime:claim-rule-version claim))))
         (method-moved
           (and methodp
                (not (equal method
                            (graph-db.spacetime:claim-method claim)))))
         (retracted (not (graph-db.spacetime:claim-current-p claim))))
    (if (not (or extent-moved version-moved method-moved retracted))
        claim
        (let ((c (graph-db:copy claim)))
          (when version-moved
            (setf (graph-db.spacetime:claim-rule-version c) version))
          (when extent-moved
            (setf (graph-db.spacetime:claim-extent c) extent))
          (when method-moved
            (setf (graph-db.spacetime:claim-method c) method))
          (when retracted
            (setf (graph-db.spacetime:claim-transaction-extent-sexp c)
                  (graph-db.spacetime:extent->sexp
                   (graph-db.spacetime::%open-transaction-extent
                    (graph-db.spacetime::%st-now)))))
          (graph-db:save c)
          c))))

(defun %current-first (claims)
  "CLAIMS with the current ones ahead of the retracted, order otherwise
kept: a reconcile that meets a current claim and a retracted twin of one
identity keeps the current one and leaves the other alone (D4)."
  (stable-sort (copy-list claims)
               (lambda (a b) (and a (not b)))
               :key #'graph-db.spacetime:claim-current-p))

(defun %store-name (graph)
  "GRAPH's name as a DERIVED-FROM record's METHOD carries it: the
downcased graph name, cl-llm's STORE-NAME convention (spec §10).  A
store a rule reads must be keyword-named (recon B5); %NORMALIZE-SCOPE
is where a scope is refused for it, before the rule is resolved, and
this CHECK-TYPE is belt and braces for every other caller."
  (let ((name (graph-db:graph-name graph)))
    (check-type name keyword)
    (string-downcase (symbol-name name))))

(defun %normalize-scope (graph scope)
  "SCOPE as RUN-RULE reads it: the open stores a body may read, GRAPH
first and once (spec §10).  Signals on anything that is not an open
store, and on a store that is not keyword-named -- %STORE-NAME
downcases its SYMBOL-NAME (recon B5) -- so both are refused before the
rule is resolved.  GRAPH is checked on the same terms: it is a store
the rule reads and names in a record like any other.  Duplicates are
dropped: a store named twice would answer every route twice and so
double every solution."
  (dolist (g (cons graph scope))
    (unless (typep g 'graph-db::graph)
      (error "A store a rule reads must be an open store; ~S is not."
             g))
    (unless (keywordp (graph-db:graph-name g))
      (error "A store a rule reads must be keyword-named; ~S is not."
             (graph-db:graph-name g))))
  (let ((others (remove-duplicates scope :test #'eq :from-end t)))
    (cons graph (remove graph others :test #'eq))))

(defun %check-no-foreign-read-in-transaction (what foreign)
  "Refuses WHAT (an operator-facing name) when FOREIGN names a store and
a transaction is open: a read-write transaction refuses every foreign
read, snapshot or no snapshot (transactions.lisp, GH #53), so the read
would signal CROSS-GRAPH-TRANSACTION-ERROR mid-run.  An operator error,
not a report (S3-F1)."
  (when (and foreign graph-db::*transaction*)
    (error "~A with a foreign store in :SCOPE reads outside a ~
transaction; call it outside one (GH #53)." what)))

(defun %premise-ref (node graph)
  "A premise as the reconcile carries it: (IDENTITY-KEY . STORE-NAME),
STORE-NAME NIL for the rule's own GRAPH (S3-P3).  Call this INSIDE the
snapshot NODE was read under: a node an INDEX-LOOKUP returned under a
snapshot is not self-contained once the snapshot exits (recon C4).
An unstamped node is the engine's \"unknown, not foreign\":
NODE-HOME-GRAPH defaults it to GRAPH (node-class.lisp), so the premise
is recorded as the own store's rather than searched for (S3-F4).
Unreachable today -- every lookup stamps NODE-GRAPH (recon B3)."
  (let ((home (graph-db::node-home-graph node graph)))
    (cons (graph-db.spacetime:claim-identity-key node)
          (and (not (eq home graph)) (%store-name home)))))

(defun %merge-store-name (old new)
  "The store name one premise keeps when it is named twice: the own
store's NIL beats any name, and between two names the FIRST wins
(S3-P3).  One rule for both merge sites -- %MERGE-PREMISE-REFS within a
solution set, %RECONCILE-PROVENANCE across derived claims."
  (and old new old))

(defun %merge-premise-refs (refs more)
  "REFS with MORE added, one entry per identity key, the store name
merged by %MERGE-STORE-NAME.  Order is first-seen, so which records a
run writes does not depend on hash order."
  (let ((out refs))
    (dolist (r more out)
      (let ((seen (assoc (car r) out :test #'string=)))
        (if (null seen)
            (setf out (nconc out (list r)))
            (setf (cdr seen)
                  (%merge-store-name (cdr seen) (cdr r))))))))

(defun %merging-rule-p (compiled)
  "True when COMPILED's solutions merge into runs (derived validity
§7.1): a temporal head family under :PREMISES or :STATED, not
recursive, and not inside a recursive stratum."
  (and (not *merging-suspended*)
       (graph-db.spacetime:claim-family-temporal-p
        (compiled-rule-family compiled))
       (member (rule-spec-extent-policy (compiled-rule-spec compiled))
               '(:premises :stated))
       (not (%compiled-recursive-p compiled))))

(defun %base-tuple-key (sns skey rel ons okey)
  "A derived claim's base tuple, its identity less the extent start:
%DEDUPE-KEY's first five components, EQUAL-comparable."
  (list sns skey rel ons okey))

(defun %merge-runs (entries)
  "ENTRIES -- (ARGS . PREMISES) conses of one base tuple, ARGS carrying
:EXTENT -- merged into runs: the maximal periods that do not overlap
and do not abut (derived validity §7.1).  Entries with no extent
collapse into one, first; the others sort by start and fold, an entry
joining the run when EXTENT-UNION with :GAP-NSEC 1 answers.  A run's
ARGS are its first entry's with the run's extent, its PREMISES the
union.  The inputs are not mutated.  => a fresh list, in run order."
  (labels ((copy-refs (refs)
             (mapcar (lambda (r) (cons (car r) (cdr r))) refs))
           (start< (a b)
             (let ((x (temporal-extent:bound-earliest
                       (temporal-extent:extent-start a)))
                   (y (temporal-extent:bound-earliest
                       (temporal-extent:extent-start b))))
               (cond ((eq x :unbounded) (not (eq y :unbounded)))
                     ((eq y :unbounded) nil)
                     (t (local-time:timestamp< x y)))))
           (run (args premises extent)
             (let ((copy (copy-list args)))
               (setf (getf copy :extent) extent)
               (cons copy premises))))
    (let* ((timeless (remove-if (lambda (e) (getf (car e) :extent))
                                entries))
           (timed (remove-if-not (lambda (e) (getf (car e) :extent))
                                 entries))
           (sorted (stable-sort
                    (copy-list timed) #'start<
                    :key (lambda (e) (getf (car e) :extent))))
           (runs '()))
      (when timeless
        (let ((premises (copy-refs (cdr (first timeless)))))
          (dolist (e (rest timeless))
            (setf premises
                  (%merge-premise-refs premises (copy-refs (cdr e)))))
          (push (cons (copy-list (car (first timeless))) premises) runs)))
      (let ((extent nil) (args nil) (premises nil))
        (dolist (e sorted)
          (let ((its (getf (car e) :extent))
                (refs (copy-refs (cdr e))))
            (if (null args)
                (setf extent its
                      args (car e)
                      premises refs)
                (let ((union
                        (temporal-extent:extent-union
                         extent its :gap-nsec 1
                         :semantics :validity :standing :inferred)))
                  (if union
                      (setf extent union
                            premises (%merge-premise-refs premises refs))
                      (progn
                        (push (run args premises extent) runs)
                        (setf extent its
                              args (car e)
                              premises refs)))))))
        (when args
          (push (run args premises extent) runs))
        (nreverse runs)))))

(defun %minus-blockers (extent blockers)
  "EXTENT less the validity of each of BLOCKERS, claim nodes (derived
validity §9): the pieces left, in time order, each a nanosecond clear
of what cut it.  A blocker with no extent blocks all time, and any
blocker drops a solution that has no extent.  => a list of extents;
(EXTENT) with no blockers."
  (cond ((null blockers) (list extent))
        ((null extent) '())
        (t
         (let ((pieces (list extent)))
           (dolist (blocker blockers pieces)
             (let ((cut (graph-db.spacetime:claim-extent blocker)))
               (setf pieces
                     (and cut
                          (loop for piece in pieces
                                append (temporal-extent:extent-difference
                                        piece cut :gap-nsec 1
                                        :semantics :validity
                                        :standing :inferred))))
               (when (null pieces)
                 (return '()))))))))

;; Tests swap %DESIRED with (SETF FDEFINITION); ECL needs NOTINLINE for
;; the swap to reach same-file callers (GH #428, #430).
(declaim (notinline %desired))
(defun %desired (compiled graph report
                &optional (goals (compiled-rule-goals compiled)))
  "The derivation GOALS asks for -- COMPILED's body by default, or a
fixpoint round's variant of it (GH #333) -- as spec §7.3 has it:
(VALUES TABLE ORDER), TABLE a dedupe key -> (ARGS . PREMISES) hash and
ORDER its keys in the order the solutions first named them; disjoint
solutions counted on REPORT and dropped.  For a merging rule (derived
validity §7.1) TABLE/ORDER are over runs: each base tuple's solutions
merge, tuples in first-seen order and a tuple's runs by start (§7.3).
Where GOALS hold a blocker's collector, the blockers' periods are cut
out of the solution's and each piece is an entry (§9, %MINUS-BLOCKERS).
A premise is (IDENTITY-KEY . STORE-NAME), read here and never as a node
(S3-P3, recon C4).  Owns REPORT's disjoint count, hence the reset:
%DERIVE cannot clear it, since a cross-store run evaluates once and
reconciles per attempt."
  (setf (rule-report-disjoint-premises report) 0)
  (let* ((spec (compiled-rule-spec compiled))
         (family (compiled-rule-family compiled))
         ;; The blockers whose collector GOALS hold, and their lists.
         (active (remove-if-not
                  (lambda (entry) (member (third entry) goals :test #'eq))
                  (compiled-rule-blockers compiled)))
         (vars (append (compiled-rule-vars compiled)
                       (mapcar #'fourth active)))
         (policy (rule-spec-extent-policy spec))
         (unary-p (compiled-rule-unary-p compiled))
         (merging-p (%merging-rule-p compiled))
         (tuples (and merging-p (make-hash-table :test 'equal)))
         (tuple-order '())
         (claims (make-hash-table :test 'equal))
         (order '()))
    (dolist (row (%solutions compiled graph report goals vars))
      (let* ((premises
               (remove-if-not
                #'graph-db::node-p
                (mapcar (lambda (v) (%term-value v row vars))
                        (compiled-rule-premise-vars compiled))))
             (sns (%namespace
                   (%term-value (compiled-rule-head-sns compiled)
                                row vars)
                   "subject"))
             (skey (%key (%term-value (compiled-rule-head-skey compiled)
                                      row vars)
                         "subject"))
             (ons (and (not unary-p)
                       (%namespace
                        (%term-value (compiled-rule-head-ons compiled)
                                     row vars)
                        "object")))
             (okey (and (not unary-p)
                        (%key (%term-value
                               (compiled-rule-head-okey compiled)
                               row vars)
                              "object"))))
        (multiple-value-bind (extent disjoint-p)
            (%solution-extent compiled premises policy row vars)
          (if disjoint-p
              (incf (rule-report-disjoint-premises report))
              ;; The refs after %PREMISE-EXTENT and inside the
              ;; evaluation, both on the nodes (recon C4); the
              ;; blockers' extents are read here for the same reason.
              (let ((refs (mapcar (lambda (n) (%premise-ref n graph))
                                  premises))
                    (blockers
                      (loop for entry in active
                            for held = (%term-value (fourth entry)
                                                    row vars)
                            when (listp held)
                              append (remove-if-not #'graph-db::node-p
                                                    held))))
                (dolist (extent (%minus-blockers extent blockers))
                  (let ((args (list* :subject-namespace sns
                                     :subject-key skey
                                     :extent extent
                                     (unless unary-p
                                       (list :object-namespace ons
                                             :object-key okey)))))
                    (if merging-p
                        (let ((bkey (%base-tuple-key
                                     sns skey
                                     (compiled-rule-relation compiled)
                                     ons okey)))
                          ;; Newest first; reversed where the runs
                          ;; merge.
                          (unless (gethash bkey tuples)
                            (push bkey tuple-order))
                          (push (cons args
                                      (%merge-premise-refs '() refs))
                                (gethash bkey tuples)))
                        (let* ((key (%dedupe-key
                                     family sns skey
                                     (compiled-rule-relation compiled)
                                     ons okey extent))
                               (entry (gethash key claims)))
                          (if entry
                              (setf (cdr entry)
                                    (%merge-premise-refs (cdr entry)
                                                         refs))
                              (progn
                                (setf (gethash key claims)
                                      (cons args
                                            (%merge-premise-refs
                                             '() refs)))
                                (push key order))))))))))))
    (when merging-p
      (dolist (bkey (nreverse tuple-order))
        (dolist (run (%merge-runs (reverse (gethash bkey tuples))))
          (let* ((run-args (car run))
                 (key (%dedupe-key
                       family
                       (getf run-args :subject-namespace)
                       (getf run-args :subject-key)
                       (compiled-rule-relation compiled)
                       (getf run-args :object-namespace)
                       (getf run-args :object-key)
                       (getf run-args :extent))))
            (setf (gethash key claims) run)
            (push key order)))))
    (values claims (nreverse order))))

(defun %ended-before-p (claim instant)
  "CLAIM's validity has a known end before INSTANT."
  (let* ((extent (graph-db.spacetime:claim-extent claim))
         (end (and extent
                   (temporal-extent:bound-latest
                    (temporal-extent:extent-end extent)))))
    (and (typep end 'local-time:timestamp)
         (local-time:timestamp< end instant))))

(defun %producer-record (graph compiled)
  "The stored RULE or PRODUCTION record for COMPILED's spec, or NIL
when the rule lives only in the image (GH #646; spec §5.2)."
  (let* ((spec (compiled-rule-spec compiled))
         (name (rule-spec-name spec)))
    (if (production-spec-p spec)
        (find-production graph name)
        (find-rule graph name))))

(defun %thing-nodes (compiled graph report args)
  "Constructor arguments naming the nodes of the ends COMPILED's head
spells with THING-KEY, made where there is none (GH #649)."
  (append
   (when (thing-key-term-p (compiled-rule-head-skey compiled))
     (list :subject-node
           (%thing-for graph report (getf args :subject-namespace)
                       (getf args :subject-key))))
   (when (thing-key-term-p (compiled-rule-head-okey compiled))
     (list :object-node
           (%thing-for graph report (getf args :object-namespace)
                       (getf args :object-key))))))

(defun %conclusion-constructor (compiled graph report)
  "A function of one identity's arguments (%DESIRED) that constructs its
claim: the only way a run constructs one.  Build it once a batch; it
holds the producer's record."
  (let* ((spec (compiled-rule-spec compiled))
         (ctor (%constructor (compiled-rule-family compiled)
                             (compiled-rule-unary-p compiled)))
         (producer-node (%producer-record graph compiled))
         (common (list* :graph graph
                        :relation (compiled-rule-relation compiled)
                        :producer (rule-producer spec)
                        :rule-version (rule-spec-version spec)
                        :standing :inferred
                        (when producer-node
                          (list :producer-node producer-node)))))
    (lambda (args)
      (apply ctor (append common
                          (%thing-nodes compiled graph report args)
                          args)))))

(defun %reconcile-claims (compiled graph report desired order
                          &key (sweep-keys nil sweep-p) existing
                               spare-ended-before)
  "Ruling P10 under D4, inside the transaction: the producer's existing
claims kept when re-derived -- with the version AND the extent this run
derives, since neither is part of every identity, and re-opened if
retracted -- RETRACTED when not (never deleted: the record stays and
DEPENDENTS-OF still answers), a retracted claim no longer derived left
as it is and counted nowhere; new identities constructed.  With
SWEEP-KEYS, an EQUAL hash of dedupe keys, only a claim under one of
them is a candidate for retraction: forward evaluation derived
DESIRED from a delta, not from the whole store, so a claim it did not
meet is not thereby lost (forward-rules design §4.1; an empty table
sweeps nothing).  That path never enumerates the producer: each key
of ORDER and of SWEEP-KEYS is resolved through EXISTING, a %EXISTING
(a lazy one when not given), inside this transaction (#457 spec §3).
A merging rule's kept current claim whose extent this run changes is
noted as a +1 change: a run is extended in place, and the strata
reading it must follow (derived validity §7.3).  With
SPARE-ENDED-BEFORE, an instant, the enumerating pass leaves alone a
current claim it did not re-derive whose validity ended before it: a
:STATED rule's plain pass (derived validity §8.6).
=> (VALUES STANDING SWEPT SPARED): an alist of (dedupe key . claim)
for every claim of the derivation that now stands, the claims
retracted here, and the claims spared."
  ;; CLAIMS-BY-PRODUCER and INDEX-LOOKUP overlay the open transaction's
  ;; writes (GH #324, #408), so the producer's claims are read BEFORE
  ;; this function constructs any: the reconcile compares against the
  ;; committed set, and a refreshed key is never a looked-up one.
  (let* ((spec (compiled-rule-spec compiled))
         (family (compiled-rule-family compiled))
         (producer (rule-producer spec))
         (version (rule-spec-version spec))
         (parent (graph-db.spacetime:claim-family-parent family))
         (note-moved (%merging-rule-p compiled))
         ;; SEEN, not an ASSOC over STANDING: *RULES-MAX-SOLUTIONS* is
         ;; 100000, and the alist scan would be quadratic in it.
         (seen (make-hash-table :test 'equal))
         (standing '())
         (swept '())
         (spared '()))
    (flet ((keep (c key)
             (incf (rule-report-kept report))
             (setf (gethash key seen) t)
             ;; The extent %DESIRED holds for this key, i.e. the FIRST
             ;; solution's where several collapsed (ruling T4-R3) --
             ;; what a fresh construction would have used.
             (let* ((was-current (graph-db.spacetime:claim-current-p c))
                    (extent (getf (car (gethash key desired)) :extent))
                    (moved (and note-moved was-current
                                (%extent-moved-p c extent)))
                    (kept (%refresh-kept c version extent)))
               (when (or moved (not was-current)) (%note-change kept 1))
               (when existing (%note-existing existing key kept))
               (push (cons key kept) standing)))
           (sweep (c)
             (let ((r (graph-db.spacetime:retract-claim c)))
               (%note-change r -1)
               (push r swept))
             (incf (rule-report-swept report))))
      (cond (sweep-p
             (unless existing
               (setf existing (%lazy-existing graph compiled)))
             (dolist (key order)
               (let ((c (%existing-claim existing key)))
                 (when c (keep c key))))
             (loop for key being the hash-keys of sweep-keys
                   unless (nth-value 1 (gethash key desired))
                     do (let ((c (%existing-claim existing key)))
                          (when (and c (graph-db.spacetime:claim-current-p
                                        c))
                            (sweep c)))))
            (t
             (dolist (c (%current-first
                         (graph-db.spacetime:claims-by-producer
                          graph parent producer)))
               (let ((key (%existing-key c family)))
                 (cond ((and (nth-value 1 (gethash key desired))
                             (not (gethash key seen)))
                        (keep c key))
                       ((not (graph-db.spacetime:claim-current-p c)))
                       ((and spare-ended-before
                             (%ended-before-p c spare-ended-before))
                        (push c spared))
                       (t (sweep c))))))))
    (let ((construct (%conclusion-constructor compiled graph report)))
      (dolist (key order)
        (unless (gethash key seen)
          (let ((claim (funcall construct (car (gethash key desired)))))
            (incf (rule-report-derived report))
            (setf (gethash key seen) t)
            (%note-change claim 1)
            (when existing (%note-existing existing key claim))
            (push (cons key claim) standing)))))
    (values standing swept spared)))

(defun %reconcile-provenance (compiled graph desired standing
                              &key (sweep-keys nil sweep-p) swept
                                   spared)
  "Spec §9 under ruling P10 and D4: one DERIVED-FROM record per (derived
claim, premise) the derivation now asks for, its METHOD the premise's
store name and NIL for the rule's own store (spec §10); records the
producer wrote that it no longer asks for are RETRACTED with their
claim, the rest kept -- re-opened if retracted -- with their
RULE-VERSION and METHOD refreshed (%REFRESH-KEPT).  SWEEP-KEYS and
SWEPT as %RECONCILE-CLAIMS has them: with SWEEP-KEYS, a record is a
candidate for retraction only when its derived claim is in STANDING
under a sweep key or among SWEPT; records of other claims are kept
as they are and wanted ones still added -- DESIRED is then partial and
a record it does not name may still be supported (§4.1).  With
SWEEP-KEYS the records are read per claim of STANDING and SWEPT, never
per producer (#457 spec §3).  The records of the claims in SPARED
(%RECONCILE-CLAIMS) are left as they are."
  (let* ((spec (compiled-rule-spec compiled))
         (producer (rule-producer spec))
         (version (rule-spec-version spec))
         (wanted (make-hash-table :test 'equal))
         (kept (make-hash-table :test 'equal))
         (touched (make-hash-table :test 'equal))
         (spared-keys (make-hash-table :test 'equal))
         (derived-nodes (make-hash-table :test 'equal)))
    (dolist (c spared)
      (setf (gethash (graph-db.spacetime:claim-identity-key c)
                     spared-keys)
            t))
    (when sweep-p
      (loop for (key . claim) in standing
            when (gethash key sweep-keys)
              do (setf (gethash (graph-db.spacetime:claim-identity-key
                                 claim)
                                touched)
                       t))
      (dolist (c swept)
        (setf (gethash (graph-db.spacetime:claim-identity-key c) touched)
              t)))
    (loop for (key . claim) in standing
          for derived-key = (graph-db.spacetime:claim-identity-key claim)
          do (setf (gethash derived-key derived-nodes) claim)
             (dolist (p (cdr (gethash key desired)))
               (let ((pair (cons derived-key (car p))))
                 (multiple-value-bind (name seen) (gethash pair wanted)
                   ;; Same rule as within a solution set (S3-P3).
                   (setf (gethash pair wanted)
                         (if seen
                             (%merge-store-name name (cdr p))
                             (cdr p)))))))
    ;; One record per pair: a pair already kept is a duplicate and goes
    ;; with the records the derivation no longer asks for, as does a
    ;; record under this producer that is not a DERIVED-FROM at all.
    (flet ((reconcile-record (r)
             (let ((pair (cons (graph-db.spacetime:claim-subject-key r)
                               (graph-db.spacetime:claim-object-key r))))
               (multiple-value-bind (name wanted-p) (gethash pair wanted)
                 (cond ((and wanted-p
                             (not (gethash pair kept))
                             (string= "derived-from"
                                      (graph-db.spacetime:claim-relation
                                       r))
                             (%record-in-form-p graph r name (cdr pair)))
                        (setf (gethash pair kept) t)
                        ;; No extent on a DERIVATION record, ever; NIL
                        ;; never differs from the NIL it stores.
                        (%refresh-kept r version nil name))
                       ;; Wanted, but in the other form or ending at
                       ;; another node: written again below (#636 6.1).
                       ;; A record of the same identity tuple goes, as a
                       ;; retracted one still holds the tuple; one of the
                       ;; other (a store changed) is retracted.
                       ((and wanted-p
                             (string= "derived-from"
                                      (graph-db.spacetime:claim-relation
                                       r))
                             (not (%record-in-form-p graph r name
                                                     (cdr pair))))
                        (cond ((and (null name)
                                    (%claim-object-in-claim-p r))
                               (graph-db:mark-deleted r)
                               (graph-db::allow-same-key-replacement r))
                              ((graph-db.spacetime:claim-current-p r)
                               (graph-db.spacetime:retract-claim r))))
                       ((gethash (graph-db.spacetime:claim-subject-key r)
                                 spared-keys))
                       ((and (graph-db.spacetime:claim-current-p r)
                             (or (not sweep-p)
                                 (gethash
                                  (graph-db.spacetime:claim-subject-key r)
                                  touched)))
                        (graph-db.spacetime:retract-claim r)))))))
      (if sweep-p
          ;; #457 spec §3: the records of the claims this step stands or
          ;; swept, one subject-index read each, this producer's only --
          ;; the set the enumerating pass would have met for them.
          (let ((done (make-hash-table :test 'equal)))
            (dolist (claim (append (mapcar #'cdr standing) swept))
              (let ((dkey (graph-db.spacetime:claim-identity-key claim)))
                (unless (gethash dkey done)
                  (setf (gethash dkey done) t)
                  (dolist (r (%current-first
                              (graph-db.spacetime:claims-touching
                               graph 'derivation :claim dkey
                               :role :subject)))
                    (when (string= producer
                                   (graph-db.spacetime:claim-producer r))
                      (reconcile-record r)))))))
          (dolist (r (%current-first
                      (graph-db.spacetime:claims-by-producer
                       graph 'derivation producer)))
            (reconcile-record r))))
    (maphash (lambda (pair name)
               (unless (gethash pair kept)
                 (if name
                     (make-derivation-binary
                      :graph graph :subject-namespace :claim
                      :subject-key (car pair) :relation "derived-from"
                      :object-namespace :claim-elsewhere
                      :object-key (cdr pair)
                      :producer producer :rule-version version
                      :method name :standing :inferred)
                     (let ((subj (gethash (car pair) derived-nodes))
                           (obj (graph-db.spacetime:claim-by-identity-key
                                 graph (cdr pair))))
                       (when (and subj obj)
                         (graph-db.spacetime:make-claim
                          'derivation :graph graph
                          :subject-namespace :claim :subject-key (car pair)
                          :subject-node subj :relation "derived-from"
                          :object-namespace :claim :object-key (cdr pair)
                          :object-node obj
                          :producer producer :rule-version version
                          :method nil :standing :inferred))))))
             wanted)))

(defun %claim-object-in-claim-p (record)
  "True when RECORD's object is in :CLAIM: the identity tuple an edge to
a premise in this store has (GH #636)."
  (eq :claim (graph-db.spacetime:claim-object-namespace record)))

(defun %record-in-form-p (graph record name premise-key)
  "True when derivation RECORD has the form its pair is written in now:
a vertex record for a premise in another store (NAME), else an edge
ending at the premise's current node in GRAPH (GH #636, spec 6.1)."
  (if name
      (not (typep record 'graph-db:edge))
      ;; From the node the edge ends at, not from the key: a retracted
      ;; premise's key is a read of its subject's claims (GH #658).
      (let ((end (and (typep record 'graph-db:edge)
                      (graph-db:lookup-edge-end (graph-db:to record)
                                                :graph graph))))
        (and end
             (graph-db.spacetime::%claim-p end)
             (not (graph-db:deleted-p end))
             (equal premise-key
                    (graph-db.spacetime:claim-identity-key end))
             (or (graph-db.spacetime:claim-current-p end)
                 (null (graph-db.spacetime::%current-claim-by-identity
                        graph premise-key)))))))

(defun %derive (compiled graph report desired order
                &key spare-ended-before)
  "Spec §7 as ruling P10 has it, inside the transaction: reconcile the
claims DESIRED/ORDER name, and their provenance, against what stands.
SPARE-ENDED-BEFORE is %RECONCILE-CLAIMS'.
The three counts are REPORT's, so an attempt starts by clearing them:
CALL-WITH-TRANSACTION re-invokes its thunk on VALIDATION-CONFLICT
(*MAXIMUM-TRANSACTION-ATTEMPTS*, transactions.lisp) and a retry must
report what it did, not what it and every earlier attempt did.  On a
retry only this runs: RUN-RULE's caller computed DESIRED/ORDER, and a
cross-store evaluation is never repeated (S3-P2).  The disjoint count
is %DESIRED's for the same reason."
  (setf (rule-report-derived report) 0
        (rule-report-kept report) 0
        (rule-report-swept report) 0)
  (%reset-changes)
  (multiple-value-bind (standing swept spared)
      (%reconcile-claims compiled graph report desired order
                         :spare-ended-before spare-ended-before)
    (%reconcile-provenance compiled graph desired standing
                           :swept swept :spared spared)
    report))

;;; Refusals

(defun %parent-of (class-name)
  "CLASS-NAME's claim family parent when it is an arity subclass, else
itself."
  (let ((f (find-if
            (lambda (f)
              (subtypep class-name
                        (graph-db.spacetime:claim-family-parent f)))
            (alexandria:hash-table-values
             graph-db.spacetime::*claim-families*))))
    (if f (graph-db.spacetime:claim-family-parent f) class-name)))

(defun %claim-parent-or-maker (class-name)
  (let ((parent (%parent-of class-name)))
    (if (gethash parent graph-db.spacetime::*claim-families*)
        parent
        :thing-maker)))

(defun %violation-family (c)
  "The claim family a commit refusal names, as the report's tag, else
:RULE; :THING-MAKER for a class that is no claim's, since in a run only
a maker writes one (GH #649).  The report's tag vocabulary is closed
(docs/rules.md), so a CONSTRAINT-VIOLATION none of the three name is the
rule's own fault rather than a fourth kind of tag."
  (typecase c
    (graph-db.spacetime:extent-disjointness-violation
     (graph-db.spacetime:edv-claim-class c))
    (graph-db:unique-constraint-violation
     (%claim-parent-or-maker (graph-db:ucv-class-name c)))
    (graph-db:value-constraint-violation
     (%claim-parent-or-maker (graph-db:vcv-class-name c)))
    (t :rule)))

(defun %under-snapshots (graphs thunk)
  "THUNK under one composed read snapshot per graph in GRAPHS (GH #53).
Each store is internally consistent; under a shared system clock the
epochs come from one counter, so they are comparable and equal when
nothing commits between the acquisitions (#168, recon C2).  Without one
they are not comparable at all."
  (if (null graphs)
      (funcall thunk)
      (graph-db:call-with-read-snapshot
       (lambda () (%under-snapshots (rest graphs) thunk))
       (first graphs))))

;;; The fixpoint loop (spec §3, GH #333)

(defun %recursive-goal-p (goal own)
  "GOAL is one %VARIANTS can substitute: a CLAIM/7 goal reading a
relation in OWN (the stratum's own relations) through a plain
variable ?C.  The one criterion %VARIANTS and %COMPILED-RECURSIVE-P
share (M2), so the two can never disagree."
  (and (%engine-goal-p goal "CLAIM" 7)
       (stringp (sixth goal))
       (member (sixth goal) own :test #'string=)
       (%variable-p (second goal))))

(defun %variants (compiled &key all-goals
                             (goals (compiled-rule-goals compiled)))
  "One goal list per recursive CLAIM/7 goal of COMPILED
(%RECURSIVE-GOAL-P) -- or, with ALL-GOALS, per CLAIM/7 and
CLAIM-ABSENT/7 goal with a plain variable ?c and a string relation,
whatever stratum it reads, which is how forward evaluation answers a
body from a commit's delta (forward-rules design §4.1): a RULE-DELTA/2
generator for that goal's ?c, then
the goal itself, then every OTHER goal in its original relative order.
The substituted goal runs FIRST, not merely before its own original
position: with ?c bound by the generator it is a node-bound filter
regardless of what else is bound yet (facts.lisp, the (NODE-P C)
route), so moving it first costs nothing -- and is necessary when a
rule has more than one recursive goal, since an EARLIER, still-
unbound one would otherwise reach %UNBOUND-CLAIM-SCAN before the
substitution ever runs (I1, GH #333).  NIL when COMPILED has no
recursive goal."
  (let ((own (compiled-rule-stratum-relations compiled))
        (variants '()))
    (loop for goal in goals
          for i from 0
          when (if all-goals
                   (and (%claim-read-goal-p goal)
                        (or (stringp (sixth goal))
                            ;; A family read wide: RULE-DELTA/2 binds
                            ;; the relation alongside (#469).
                            (%family-wide-goal-p goal))
                        (%variable-p (second goal)))
                   (%recursive-goal-p goal own))
            do (push (list* (list 'graph-db::rule-delta
                                  (second goal) (sixth goal))
                           goal
                           (append (subseq goals 0 i)
                                   (subseq goals (1+ i))))
                     variants))
    (nreverse variants)))

(defun %compiled-recursive-p (compiled)
  "COMPILED has at least one goal %VARIANTS can substitute
(%RECURSIVE-GOAL-P) -- the same test %VARIANTS uses (M2, GH #333), so
a rule this calls recursive always has a variant to run, and a rule
with a variant is always recursive by this test too.  Two different
rules deriving the same relation from unrelated reads share a stratum
without being recursive -- ROUTED and WALKER (run-tests.lisp) is
exactly that -- so stratum SIZE alone is not the test."
  (let ((own (compiled-rule-stratum-relations compiled)))
    (and (some (lambda (g) (%recursive-goal-p g own))
               (compiled-rule-goals compiled))
         t)))

(defun %merge-desired (into order-head order-tail table order)
  "TABLE/ORDER merged into INTO (a dedupe-key hash) and the
ORDER-HEAD/ORDER-TAIL list it keys, premises merged as within one
solution set; ORDER-TAIL is the list's last cons cell (or NIL when
empty), extended in O(1) rather than walked with NCONC per key (M1,
GH #333).  => (values ORDER-HEAD ORDER-TAIL NEW-KEYS), NEW-KEYS the
identities this call actually added, in order."
  (let ((new-keys '()))
    (dolist (key order
             (values order-head order-tail (nreverse new-keys)))
      (let ((entry (gethash key table))
            (have (gethash key into)))
        (if have
            (setf (cdr have) (%merge-premise-refs (cdr have) (cdr entry)))
            (let ((cell (list key)))
              (setf (gethash key into) entry)
              (push key new-keys)
              (if order-tail
                  (setf (cdr order-tail) cell)
                  (setf order-head cell))
              (setf order-tail cell)))))))

(defun %round-delta (compiled graph desired existing new-keys
                     &optional report)
  "NEW-KEYS -- identities %MERGE-DESIRED reports as first seen this
round -- resolved against EXISTING (already standing) or constructed.
=> (values new-claims constructed-count).  Never revisits an old key:
the caller passes only the keys this round added (M1), and this
function reports a COUNT rather than incrementing REPORT's DERIVED
itself, so a cross-store round's retry can set it idempotently
instead of re-incrementing it (I5, GH #333).  Trap: a kept claim is
brought to this run's version and extent (%REFRESH-KEPT) BEFORE it
enters the delta -- it is a premise for every claim a later round
derives from it, and the extent it was first derived with may no
longer be the one its own premises give (I1).  REPORT is for a rule that
makes things (GH #649)."
  (let ((construct (%conclusion-constructor compiled graph report))
        (version (rule-spec-version (compiled-rule-spec compiled)))
        (constructed 0))
    (values
     (mapcar (lambda (key)
               (let ((args (car (gethash key desired)))
                     (have (%existing-claim existing key)))
                 (%note-existing
                  existing key
                  (if have
                      (let ((was-current
                              (graph-db.spacetime:claim-current-p have))
                            (kept (%refresh-kept have version
                                                 (getf args :extent))))
                        (unless was-current (%note-change kept 1))
                        kept)
                      (let ((claim (funcall construct args)))
                        (incf constructed)
                        (%note-change claim 1)
                        claim)))))
             new-keys)
     constructed)))

(defun %index-derived-claims (table rel claims unary-p)
  "CLAIMS -- this round's fresh delta for relation REL -- added to
TABLE's DERIVED-INDEX for REL, creating it if needed: BY-SUBJECT and
BY-OBJECT keyed like CLAIM/7's own index routes -- (namespace . key)
-- BY-OBJECT skipped when UNARY-P; ALL always.  What
*CLAIM-DERIVED-THIS-RUN* answers from: a rule with more than one
recursive goal still sees what its OTHER goal already derived this
run (GH #333, C1)."
  (let ((idx (or (gethash rel table)
                (setf (gethash rel table)
                      (graph-db:make-derived-index)))))
    (dolist (c claims)
      (push c (gethash (cons (graph-db.spacetime:claim-subject-namespace
                              c)
                             (graph-db.spacetime:claim-subject-key c))
                       (graph-db:derived-index-by-subject idx)))
      (unless unary-p
        (push c (gethash
                 (cons (graph-db.spacetime:claim-object-namespace c)
                       (graph-db.spacetime:claim-object-key c))
                 (graph-db:derived-index-by-object idx))))
      (push c (graph-db:derived-index-all idx)))))

(defun %stratum-base-facts (scope stratum producers)
  "The stratum's BASE facts: every claim of one of the stratum's
relations, in every store in SCOPE, whose producer is none of
PRODUCERS' -- what round 0's delta is seeded with, so a recursive
goal, which reads the delta and never the relation, still sees the
facts its closure starts from (ruling R10, spec §3, GH #333).
=> an EQUAL hash relation -> claims.

Retracted claims included, as CLAIM/7 answers them: the goal a variant
substitutes must answer what the goal it replaces would, or which
recursive goal the fixpoint feeds would change the rule's meaning; a
body that wants currency says CLAIM-CURRENT, exactly as it must of a
plain read.  The seed is NOT indexed into *CLAIM-DERIVED-THIS-RUN*: a
base fact is not the stratum's own output, so no exclusion hides it
from a plain read, and indexing it would answer it twice.  A seeded
claim is a premise like any other and is never the producer's, so no
reconcile ever keeps or sweeps it.

Cost: one typed family walk per family the stratum derives into, per
store, per stratum run -- the shape %UNBOUND-CLAIM-SCAN uses, without
its cost-unbounded refusal, this being the loop's own walk and not a
goal a budget must preempt; a per-relation index would retire it
(kraison/vivace-graph#350's sibling).  Traps: call it under the same
snapshots as the round that reads it, and note MAP-VERTICES records
its reads, so on the single-store path the whole family joins the
write transaction's read set (docs/rules.md)."
  (let ((seed (make-hash-table :test 'equal))
        (relations (compiled-rule-stratum-relations (first stratum))))
    (dolist (family (remove-duplicates
                     (mapcar #'compiled-rule-family stratum))
                    seed)
      (progn
        (dolist (g scope)
          (dolist (c (graph-db.spacetime:map-claims #'identity g family
                                                    :collect-p t))
            (let ((rel (graph-db.spacetime:claim-relation c)))
              (when (and (member rel relations :test #'string=)
                         (not (assoc (graph-db.spacetime:claim-producer c)
                                     producers :test #'string=)))
                (push c (gethash rel seed))))))))))

(defstruct (%stratum-run (:constructor %make-stratum-run))
  "One rule's state while %RUN-STRATUM iterates it to a fixpoint (GH
#333): COMPILED and REPORT are the rule and its report; FAMILY is the
parent class MISSING-CLAIM-IDENTITY-COMPONENT is tagged with, the same
tag RUN-RULE uses; DESIRED/ORDER/ORDER-TAIL accumulate across rounds as
%MERGE-DESIRED folds each round's solutions in, ORDER-TAIL its last
cons cell for an O(1) append (M1); EXISTING is a %EXISTING over the
producer's standing claims, seeded before round 0 on the full path and
lazy on a delta run (#457); NEW-KEYS is the identities %MERGE-DESIRED
reports as first seen THIS round, reset before each round's evaluation
and consumed by %ROUND-DELTA, so a round never rescans the whole
cumulative ORDER.  For a merging rule on a delta run NEW-KEYS holds
the base tuples this round's solutions named and TUPLES every one
reconciled so far (derived validity §4)."
  compiled report family
  (desired (make-hash-table :test 'equal)) (order '()) order-tail
  existing new-keys (tuples (make-hash-table :test 'equal)))

(defstruct (%existing (:constructor %make-existing))
  "A rule's standing claims by dedupe key, as %ROUND-DELTA and the
delta paths' reconcile resolve them (#457 spec §2): TABLE maps a key to
its claim, or to NIL for a cached miss; under LAZY-P a key TABLE lacks
is resolved through %CLAIM-BY-DEDUPE-KEY on GRAPH for COMPILED and
remembered.  The full path seeds TABLE with the whole derivation
(%SEEDED-EXISTING); the forward path starts empty (%LAZY-EXISTING).
SUBJECTS maps (subject namespace, key, relation) to what
%SUBJECT-CLAIMS-BY-KEY read for it, once for all its keys (GH #658)."
  (table (make-hash-table :test 'equal))
  (subjects (make-hash-table :test 'equal))
  lazy-p graph compiled)

;; A test swaps it (CLAUDE.md, engine traps).
(declaim (notinline %map-producer-claims))
(defun %map-producer-claims (fn graph compiled subject)
  "Call FN on each claim COMPILED's producer holds under SUBJECT, a list
\(namespace key relation), current or retracted, and on its dedupe key.
Bounded by the subject, never by the derivation (#457): a caller with
many keys of one subject files them in one pass (GH #658)."
  (let ((family (compiled-rule-family compiled))
        (producer (rule-producer (compiled-rule-spec compiled))))
    (dolist (c (graph-db:index-lookup
                graph (graph-db.spacetime:claim-family-parent family)
                graph-db::+claim-subject-relation-index-slots+ subject))
      (when (string= producer (graph-db.spacetime:claim-producer c))
        (funcall fn c (%existing-key c family))))))

(defun %subject-claims-by-key (graph compiled subject)
  "%MAP-PRODUCER-CLAIMS' claims by dedupe key, a current one before a
retracted one.  The identity constraint keeps the two from coexisting,
so that is %CLAIM-BY-IDENTITY-KEY's guard, not a tested preference."
  (let ((claims (make-hash-table :test 'equal)))
    (%map-producer-claims
     (lambda (c key)
       (let ((old (gethash key claims)))
         (when (or (null old)
                   (and (graph-db.spacetime:claim-current-p c)
                        (not (graph-db.spacetime:claim-current-p old))))
           (setf (gethash key claims) c))))
     graph compiled subject)
    claims))

(defun %claim-by-dedupe-key (graph compiled key)
  "The claim of COMPILED's producer whose %EXISTING-KEY is KEY, or NIL
when none stands (#457 spec §2)."
  (values (gethash key (%subject-claims-by-key graph compiled
                                               (subseq key 0 3)))))

(defun %existing-claim (existing key)
  "The claim EXISTING has under KEY, resolved and cached when it is
lazy; NIL when none stands."
  (multiple-value-bind (claim seen) (gethash key (%existing-table existing))
    (cond (seen claim)
          ((%existing-lazy-p existing)
           (let* ((subject (subseq key 0 3))
                  (subjects (%existing-subjects existing))
                  (claims (or (gethash subject subjects)
                              (setf (gethash subject subjects)
                                    (%subject-claims-by-key
                                     (%existing-graph existing)
                                     (%existing-compiled existing)
                                     subject)))))
             (setf (gethash key (%existing-table existing))
                   (values (gethash key claims)))))
          (t nil))))

(defun %note-existing (existing key claim)
  "CLAIM now stands under KEY: what a round kept or constructed, so a
lazy EXISTING answers it at the fixpoint without a lookup.  A seeded
table is never written: the full path's reconcile enumerates and never
consults it, and a cross-store round's retried construction would
otherwise resolve the unwound attempt's unsaved claim as standing
(#457 review, finding 1).  => CLAIM, either way."
  (when (%existing-lazy-p existing)
    (setf (gethash key (%existing-table existing)) claim))
  claim)

(defun %seeded-existing (graph compiled)
  "COMPILED's producer's existing claims, keyed by %EXISTING-KEY to the
claim itself: what a round may hand straight to its delta instead of
constructing, and what %RECONCILE-CLAIMS later sweeps or keeps (GH
#333).  The full path's %EXISTING: one CLAIMS-BY-PRODUCER read of the
whole derivation, the job's own size."
  (let ((existing (%make-existing :graph graph :compiled compiled))
        (family (compiled-rule-family compiled))
        (spec (compiled-rule-spec compiled)))
    (dolist (c (graph-db.spacetime:claims-by-producer
                graph (graph-db.spacetime:claim-family-parent family)
                (rule-producer spec)))
      (setf (gethash (%existing-key c family) (%existing-table existing))
            c))
    existing))

(defun %lazy-existing (graph compiled)
  "The delta paths' %EXISTING: empty, each key resolved when first asked
(#457 spec §2)."
  (%make-existing :lazy-p t :graph graph :compiled compiled))

(defun %refuse-stratum (runs tag text foreign &optional condition)
  "Every RUN's report refused with TAG/TEXT (and CONDITION, the one
caught, #468): a refusal anywhere in a stratum stops the whole
stratum, the previous derivation standing.
KEPT and SWEPT are always 0 here: FINISH-RUN's reconcile (the only
place either is set) is itself inside the transaction that just
unwound, on both paths, so its DECF never ran either.  Single-store:
the whole transaction unwound, so DERIVED is 0 too.  Cross-store:
earlier rounds already committed, so DERIVED keeps what they wrote;
ROUNDS (set by the caller after this) names how many (I3, spec §4,
GH #333)."
  (dolist (run runs)
    (let ((r (%stratum-run-report run)))
      (setf (rule-report-outcome r) :refused
            (rule-report-kept r) 0
            (rule-report-swept r) 0)
      (unless foreign
        (setf (rule-report-derived r) 0))
      (setf (rule-report-condition r) condition
            (rule-report-refusals r) (list (cons tag text))))))

(defun %run-stratum (graph stratum scope
                     &key forward-delta blocker-delta)
  "STRATUM (compiled rules sharing a recursive stratum) to its fixpoint
(spec §3): a recomputation reads base facts plus the delta, never the
stratum's own prior output, since that output is exactly what this
run's reconcile may still sweep.  *CLAIM-EXCLUDE-PRODUCERS* is bound
to the stratum's producers around every evaluation, round 0 included
(I1: a recursive rule always runs its %VARIANTS, even at round 0,
where an empty delta makes them answer nothing at no cost; only a
rule with no recursive goal runs its full body, and only at round 0).
A plain CLAIM/7 read of a stratum relation therefore never answers
from the stratum's own producers; only a bound ?C does (RULE-DELTA/2,
never excluded) or a hit in *CLAIM-DERIVED-THIS-RUN* -- this run's own
derivation so far, indexed like CLAIM/7's routes so a rule with more
than one recursive goal still sees what its OTHER goal already
derived this run (C1) -- bound the same way, round 0 included.
Round 0's delta is not empty but the stratum's BASE facts
(%STRATUM-BASE-FACTS, ruling R10): a recursive rule reads the delta
where its body reads the relation, so without the seed a base fact of
that relation -- one no rule of the stratum wrote -- would be a
premise for nothing.  The seed matches what a plain CLAIM/7 read would
answer, retracted claims included, and is not indexed into
*CLAIM-DERIVED-THIS-RUN*: no exclusion hides a base fact from a plain
read, so indexing it would answer it twice.

A round's delta is every identity FIRST DERIVED this run, whether
constructed or already standing (%ROUND-DELTA); claims are written
per round so the next round's rule-delta and derived-index reads see
them; the sweep and provenance rewrite happen once, at the fixpoint
(I4: in the same PER-RULE step, so a refusal there is tagged, not an
escape).

RUNS itself -- one %STRATUM-RUN per rule, so REPORT exists for every
rule of STRATUM -- is built once, before any of this: a signal while
building it would otherwise leave %REFUSE-STRATUM nothing to mark and
RUN-RULES no report at all for the stratum.  Single-store: the whole
run is ONE transaction; every mutable per-run table (and each
report's own counters) is reset at the top of RUN-TO-FIXPOINT, which
runs inside it, so a VALIDATION-CONFLICT retry starts genuinely from
scratch (I5).  A refusal leaves the previous derivation standing
exactly as a refused RUN-RULE does, and DERIVED/KEPT/SWEPT report 0
(%REFUSE-STRATUM).
Cross-store: each round evaluates under %UNDER-SNAPSHOTS and commits
in its own transaction, since a foreign read inside a transaction is
refused (GH #53); ONE-ROUND snapshots each report's DERIVED before a
round's construction and %ROUND-DELTA reports only that round's own
count, so a round's retry sets DERIVED idempotently instead of
re-incrementing it (I5).  A refusal there leaves the committed rounds'
claims standing and DERIVED counting them, but KEPT and SWEPT report 0
-- FINISH-RUN's reconcile, the only place either is set, is itself
inside the transaction that just unwound (I3); the report's ROUNDS
names how many rounds ran.  => one RULE-REPORT per rule of STRATUM, in
its input order.

FORWARD-DELTA (forward-rules design §4.1) is a relation -> claims
table, a commit's +1 claims: round 0's delta is it instead of the base
facts, every rule runs its ALL-GOALS variants in every round (so a
solution is one that names at least one delta claim), no producer is
excluded (the stratum's prior output is what a body reads), and the
reconcile sweeps nothing (:SWEEP-KEYS an empty table) -- what the
delta did not reach is not thereby lost.  Non-recursive strata take
this path too; a non-recursive rule's rounds end when the delta of its
own relations is empty.  A merging rule (%MERGING-RULE-P) is not
reconciled from its delta solutions: a run needs every derivation of
its base tuple, so the solutions only name the tuples, and
%RECONCILE-TUPLE-SET re-derives and reconciles each whole, once, in
the round that named it (derived validity §4).

BLOCKER-DELTA (derived validity §9) is a relation -> claims table, the
blockers a commit wrote, retracted or changed.  In round 0 a sequenced
rule's %BLOCKER-VARIANTS read it, and their solutions name tuples for
that round's reconcile like the positive variants'."
  (let* ((foreign (rest scope))
         (forward-sweep (and forward-delta
                             (make-hash-table :test 'equal)))
         ;; (PRODUCER . RELATION) pairs: the exclusion is scoped to the
         ;; relation each producer derives, so a body reading a stratum
         ;; producer's DERIVATION records still sees them (M3).
         (producers (mapcar (lambda (c)
                              (cons (rule-producer (compiled-rule-spec c))
                                    (compiled-rule-relation c)))
                            stratum))
         ;; Built once, before the retried thunk: a signal while
         ;; building RUNS would otherwise leave %REFUSE-STRATUM
         ;; nothing to mark for this rule, and RUN-RULES no report at
         ;; all for the stratum (GH #333).  Pure construction -- no
         ;; call here can itself signal -- so RUNS is always complete.
         (runs (mapcar (lambda (c)
                         (%make-stratum-run
                          :compiled c
                          :report (%make-rule-report
                                   :rule-name (rule-spec-name
                                               (compiled-rule-spec c))
                                   :version (rule-spec-version
                                             (compiled-rule-spec c))
                                   :stratum (compiled-rule-stratum c))
                          :family (graph-db.spacetime:claim-family-parent
                                   (compiled-rule-family c))))
                       stratum)))
    (%check-no-foreign-read-in-transaction "RUN-RULES" foreign)
    (let* ((*merging-suspended*
             (and (some #'%compiled-recursive-p stratum) t))
           (derived-table nil)
           (start (get-internal-real-time))
           (delta nil)
           (jobs '())
           (round 0))
      (labels
          ((check-recursive-goals ()
             ;; M2's safety net: %COMPILED-RECURSIVE-P and %VARIANTS
             ;; share one criterion (%RECURSIVE-GOAL-P), so this
             ;; should be unreachable; kept in case a future goal
             ;; shape splits them again.  RUNS already has a report
             ;; for every rule by now, so this can safely signal.
             (dolist (run runs)
               (let ((c (%stratum-run-compiled run)))
                 (when (and (%compiled-recursive-p c)
                            (null (%variants c)))
                   (error 'rule-run-refusal :tag :rule
                          :text (format nil "~(~A~) reads its own ~
stratum but no CLAIM/7 goal there can carry the fixpoint delta"
                                        (compiled-rule-relation c)))))))
           (reset-run (run)
             ;; I5: every mutable per-run table, and this rule's own
             ;; report counters, reset here -- inside the retried
             ;; thunk -- so a VALIDATION-CONFLICT retry starts
             ;; genuinely from scratch.  COMPILED/REPORT/FAMILY, set
             ;; once when RUNS was built, are untouched.
             (setf (%stratum-run-existing run)
                   ;; #457 spec §2: a delta run resolves per key.
                   (if forward-delta
                       (%lazy-existing graph (%stratum-run-compiled run))
                       (%seeded-existing graph (%stratum-run-compiled run)))
                   (%stratum-run-desired run) (make-hash-table :test 'equal)
                   (%stratum-run-order run) '()
                   (%stratum-run-order-tail run) nil
                   (%stratum-run-new-keys run) '()
                   (%stratum-run-tuples run) (make-hash-table
                                              :test 'equal))
             (let ((report (%stratum-run-report run)))
               (setf (rule-report-outcome report) :derived
                     (rule-report-derived report) 0
                     (rule-report-kept report) 0
                     (rule-report-swept report) 0
                     ;; M2 accumulates this across variants and
                     ;; rounds, so a retry must clear it here too.
                     (rule-report-disjoint-premises report) 0
                     (rule-report-refusals report) '())))
           (goal-lists (run)
             (let* ((c (%stratum-run-compiled run))
                    (variants (%variants c)))
               ;; Derived validity §8.1: a sequenced rule's delta
               ;; variants do not test the clock for a loss.
               (cond (forward-delta
                      (%variants c :all-goals t
                                   :goals (%all-time-goals c)))
                     (*rules-naive-rounds*
                      (list (compiled-rule-goals c)))
                     (variants variants)
                     ((zerop round) (list (compiled-rule-goals c)))
                     (t nil))))
           (evaluate (run goals &optional (rule-delta delta))
             (let ((graph-db::*claim-scope* scope)
                   (graph-db:*rule-delta* rule-delta)
                   (graph-db::*claim-exclude-producers*
                     (unless (or forward-delta *rules-naive-rounds*)
                       producers))
                   (graph-db::*claim-derived-this-run*
                     (unless (or forward-delta *rules-naive-rounds*)
                       derived-table)))
               (%desired (%stratum-run-compiled run) graph
                         (%stratum-run-report run) goals)))
           (tuple-run-p (run)
             ;; Derived validity §4: on a delta run a merging rule is
             ;; reconciled per base tuple.
             (and forward-delta
                  (%merging-rule-p (%stratum-run-compiled run))))
           (note-tuples (run goals &optional (rule-delta delta))
             ;; The delta solutions only name the tuples; the tuple
             ;; reconcile recounts their disjoint premises.
             (let* ((report (%stratum-run-report run))
                    (sofar (rule-report-disjoint-premises report))
                    (seen (%stratum-run-tuples run)))
               (dolist (key (nth-value 1 (evaluate run goals
                                                   rule-delta)))
                 (let ((tuple (butlast key)))
                   (unless (gethash tuple seen)
                     (setf (gethash tuple seen) t)
                     (push tuple (%stratum-run-new-keys run)))))
               (setf (rule-report-disjoint-premises report) sofar)))
           (reconcile-tuples (run)
             ;; => the claims now standing for this round's tuples: the
             ;; delta the next round reads, as %ROUND-DELTA's is.
             (let ((tuples (reverse (%stratum-run-new-keys run))))
               (and tuples
                    (mapcar #'cdr
                            (%reconcile-tuple-set
                             graph (%stratum-run-compiled run)
                             (%stratum-run-report run) tuples)))))
           (per-rule (run thunk)
             ;; A refusal names RUN's own family, the tag RUN-RULE uses
             ;; for the same condition (GH #333).
             (handler-case (funcall thunk)
               (graph-db.spacetime:missing-claim-identity-component (c)
                 (error 'rule-run-refusal :tag (%stratum-run-family run)
                        :text (princ-to-string c)))
               (graph-db.spacetime:unresolved-link-endpoint (c)
                 (error 'rule-run-refusal :tag :link-endpoint
                        :text (princ-to-string c)))))
           (merge-solutions (run goals)
             ;; M2: %DESIRED owns REPORT's disjoint count and resets
             ;; it per evaluation, so the total over a stratum's
             ;; variants and rounds is accumulated here, where the
             ;; rounds are.
             (let* ((report (%stratum-run-report run))
                    (sofar (rule-report-disjoint-premises report)))
               (multiple-value-bind (table order) (evaluate run goals)
                 (incf (rule-report-disjoint-premises report) sofar)
                 (multiple-value-bind (head tail new-keys)
                     (%merge-desired (%stratum-run-desired run)
                                     (%stratum-run-order run)
                                     (%stratum-run-order-tail run)
                                     table order)
                   (setf (%stratum-run-order run) head
                         (%stratum-run-order-tail run) tail)
                   (setf (%stratum-run-new-keys run)
                         (append (%stratum-run-new-keys run)
                                 new-keys))))))
           (evaluate-phase ()
             (dolist (run runs)
               (setf (%stratum-run-new-keys run) '())
               (per-rule
                run
                (lambda ()
                  (dolist (goals (goal-lists run))
                    (if (tuple-run-p run)
                        (note-tuples run goals)
                        (merge-solutions run goals)))
                  ;; §9: a changed blocker names the tuples it can
                  ;; block, once.
                  (when (and blocker-delta (zerop round)
                             (tuple-run-p run))
                    (dolist (goals (%blocker-variants
                                    (%stratum-run-compiled run)))
                      (note-tuples run goals blocker-delta)))))))
           (construct-phase (base-derived)
             ;; JOBS, not the index itself: on the cross-store path
             ;; this runs inside a transaction that may unwind and be
             ;; retried, and an attempt that unwound must leave no node
             ;; in the derived index (M4, GH #333).  Cleared here so a
             ;; retry's jobs replace the lost attempt's.
             (setf jobs '())
             (let ((next (make-hash-table :test 'equal)))
               (loop for run in runs
                     for base in base-derived
                     do (let* ((c (%stratum-run-compiled run))
                               (rel (compiled-rule-relation c)))
                          (multiple-value-bind (new count)
                              (per-rule
                               run
                               (lambda ()
                                 (if (tuple-run-p run)
                                     (reconcile-tuples run)
                                     (%round-delta
                                      c graph
                                      (%stratum-run-desired run)
                                      (%stratum-run-existing run)
                                      (%stratum-run-new-keys run)
                                      (%stratum-run-report run)))))
                            ;; A tuple run counts on its own report.
                            (when count
                              (setf (rule-report-derived
                                     (%stratum-run-report run))
                                    (+ base count)))
                            (when new
                              (setf (gethash rel next)
                                    (append (gethash rel next) new))
                              (push (list rel
                                          (compiled-rule-unary-p c)
                                          new)
                                    jobs)))))
               next))
           (evaluate-round ()
             ;; R10: round 0's delta is the stratum's base facts, so a
             ;; recursive rule -- which runs its variants only, and so
             ;; reads the delta where the body reads the relation --
             ;; still sees the facts its closure starts from (C1).
             ;; Inside EVALUATE-ROUND, hence under the cross-store
             ;; path's snapshots, like the evaluation that reads it.
             (when (zerop round)
               (cond (forward-delta (setf delta forward-delta))
                     ((not *rules-naive-rounds*)
                      (setf delta (%stratum-base-facts scope stratum
                                                       producers)))))
             (evaluate-phase))
           (one-round ()
             (let* ((base-derived
                      (mapcar (lambda (r)
                                (rule-report-derived
                                 (%stratum-run-report r)))
                              runs))
                    (next
                      (if foreign
                          (progn
                            (%under-snapshots scope #'evaluate-round)
                            (%writing-conclusions (graph)
                              (construct-phase base-derived)))
                          (progn (evaluate-round)
                                 (construct-phase base-derived)))))
               (dolist (j jobs)
                 (%index-derived-claims derived-table (first j)
                                        (third j) (second j)))
               (values next (plusp (hash-table-count next)))))
           (finish-run (run)
             (per-rule
              run
              (lambda ()
                ;; I4: provenance in the SAME per-rule step as
                ;; reconcile, so a refusal in either is tagged.
                (multiple-value-bind (standing swept)
                    (apply #'%reconcile-claims
                           (%stratum-run-compiled run) graph
                           (%stratum-run-report run)
                           (%stratum-run-desired run)
                           (%stratum-run-order run)
                           (and forward-sweep
                                (list :sweep-keys forward-sweep
                                      :existing
                                      (%stratum-run-existing run))))
                  (apply #'%reconcile-provenance
                         (%stratum-run-compiled run) graph
                         (%stratum-run-desired run) standing
                         :swept swept
                         (and forward-sweep
                              (list :sweep-keys forward-sweep))))))
             ;; %RECONCILE-CLAIMS' own pass counts every desired key
             ;; already standing (via CLAIMS-BY-PRODUCER, GH #324, or
             ;; the lazy table on a delta run, #457) as
             ;; KEPT -- including a key %ROUND-DELTA constructed
             ;; earlier this run, since by now it stands too.  DERIVED
             ;; is never double-counted, so decrementing KEPT by it
             ;; corrects the overlap (the plan's chosen option).
             (decf (rule-report-kept (%stratum-run-report run))
                   (rule-report-derived (%stratum-run-report run))))
           (run-to-fixpoint ()
             (check-recursive-goals)
             ;; I5: reset here, inside the transaction thunk (the one
             ;; transaction for single-store; ONE-ROUND handles the
             ;; cross-store per-round reset), so a VALIDATION-CONFLICT
             ;; retry starts genuinely from scratch.
             (mapc #'reset-run runs)
             (%reset-changes)
             (setf derived-table (make-hash-table :test 'equal)
                   round 0
                   delta nil)
             (loop
               (when (>= round *rules-max-rounds*)
                 (error 'rule-run-refusal :tag :rounds
                        :text (format nil "no fixpoint after ~D ~
rounds" *rules-max-rounds*)))
               (multiple-value-bind (next any) (one-round)
                 (setf delta next)
                 (incf round)
                 (unless any (return))))
             ;; A tuple run reconciled each tuple whole in its round.
             (let ((unfinished (remove-if #'tuple-run-p runs)))
               (if foreign
                   (%writing-conclusions (graph)
                     (mapc #'finish-run unfinished))
                   (mapc #'finish-run unfinished)))))
        (handler-case
            (if foreign
                (run-to-fixpoint)
                (%writing-conclusions (graph)
                  (run-to-fixpoint)))
          (rule-run-refusal (c)
            (%refuse-stratum runs (rule-run-refusal-tag c)
                             (rule-run-refusal-text c) foreign c))
          ;; Before PROLOG-ERROR, its superclass (recon A16, PF2).
          (graph-db:prolog-permission-error (c)
            (%refuse-stratum runs :rule (princ-to-string c) foreign c))
          (graph-db:prolog-error (c)
            (%refuse-stratum runs (%budget-or-stopped c)
                             (princ-to-string c) foreign c))
          (graph-db:constraint-violation (c)
            (%refuse-stratum runs (%violation-family c)
                             (princ-to-string c) foreign c))
          (graph-db:query-precondition-error (c)
            (%refuse-stratum runs :rule (princ-to-string c) foreign c)))
        (dolist (run runs)
          (setf (rule-report-rounds (%stratum-run-report run)) round
                (rule-report-elapsed (%stratum-run-report run))
                (/ (- (get-internal-real-time) start)
                   (float internal-time-units-per-second 1.0d0))))
        (mapcar #'%stratum-run-report runs)))))


(defun %run-compiled-rule (graph rule &key scope history)
  "Run RULE, compiling it if needed, and reconcile its derivation.
A sequenced rule takes %RUN-PRESENT-PASS, or with HISTORY the body over
all time with the full sweep; a :STATED rule's plain pass spares its
ended runs (derived validity §8.2, §8.3, §8.6)."
  (let* ((scope (%normalize-scope graph scope))
         (foreign (rest scope))
         (spec (if (compiled-rule-p rule)
                   (compiled-rule-spec rule)
                   (%resolve-rule graph rule)))
         (report (%make-rule-report :rule-name (rule-spec-name spec)
                                    :version (rule-spec-version spec)))
         (start (get-internal-real-time))
         (compiled (and (compiled-rule-p rule) rule))
         (graph-db::*evaluation-instant*
           (or graph-db::*evaluation-instant*
               (graph-db.spacetime::%st-now)))
         ;; A body goal that walks a link walks as of the run's own
         ;; instant: one run, one clock (GH #630, design 5.9).
         (graph-db.spacetime:*claim-walk-instant*
           graph-db::*evaluation-instant*))
    (%check-no-foreign-read-in-transaction "RUN-RULE" foreign)
    (flet ((refuse (tag text &optional condition)
             (setf (rule-report-outcome report) :refused
                   (rule-report-derived report) 0
                   (rule-report-kept report) 0
                   (rule-report-swept report) 0
                   (rule-report-disjoint-premises report) 0
                   (rule-report-condition report) condition)
             (setf (rule-report-refusals report)
                   (append (rule-report-refusals report)
                           (list (cons tag text))))))
      ;; Compiled outside the transaction and in its own HANDLER-CASE:
      ;; the family a commit refusal is tagged with is known only after.
      (handler-case
          (progn
            ;; I2: RULE itself, disabled or unrunnable in this store,
            ;; is refused before any compile -- whether or not it
            ;; turns out to be part of a recursive stratum, so a
            ;; disabled rule never derives, and a disabled MEMBER of a
            ;; stratum is never silently missing from it (GH #333).
            (cond ((not (rule-spec-enabled spec))
                   (error 'rule-run-refusal :tag :rule
                          :text "rule is disabled"))
                  ((not (%runnable-spec-p graph spec))
                   (error 'rule-run-refusal :tag :rule
                          :text "rule is not runnable in this store")))
            ;; DERIVATION too: without it there is nowhere to record
            ;; provenance, and the store never ran DEF-RULES-SCHEMA.
            (dolist (needed (list (rule-spec-family spec) 'derivation))
              (unless (%graph-declares-p graph needed)
                (error 'rule-run-refusal :tag :rule
                       :text (format nil "~(~S~) does not carry ~(~A~)"
                                     (graph-db:graph-name graph)
                                     needed))))
            (unless compiled
              (setf compiled (compile-rule graph spec))))
        (rule-compile-error (c)
          (setf compiled nil)
          (refuse :rule (rule-compile-error-reason c) c))
        (rule-run-refusal (c)
          (setf compiled nil)
          (refuse (rule-run-refusal-tag c) (rule-run-refusal-text c) c)))
      (when compiled
        ;; I2: the STRATUM decides the path, not this rule's own
        ;; recursiveness -- RUN-RULES gates on SOME member being
        ;; recursive and RUN-RULE must agree, or RUN-RULE on the
        ;; non-recursive member of a recursive stratum (the base case
        ;; of a closure) would derive that member alone and report no
        ;; stratum.  MEMBERS is resolved whenever the rule is itself
        ;; recursive OR its stratum names more than it: a SELF-
        ;; recursive rule alone in its stratum still needs its member
        ;; list, since %RUN-STRATUM given none has no first rule to
        ;; read the stratum's relations from (GH #333).
        (let* ((names (compiled-rule-stratum compiled))
               (broken nil)
               (members
                 (when (or (%compiled-recursive-p compiled) (rest names))
                   (remove-if-not
                    (lambda (s)
                      (and (member (rule-spec-name s) names
                                   :test #'string=)
                           (%runnable-spec-p graph s)))
                    (rules-in-scope graph))))
               ;; SPEC is guaranteed enabled and runnable by now
               ;; (above), hence a member of its own STRATUM names,
               ;; hence among OTHERS.  A sibling that does not compile
               ;; is recorded rather than signalled: it refuses the
               ;; stratum path (an absent member makes the fixpoint
               ;; incomplete, M8) and is irrelevant to the plain one.
               ;; Every member is compiled before the path is chosen --
               ;; recursiveness is a property of the compiled rule.
               (others
                 (loop for s in members
                       for c = (handler-case (compile-rule graph s)
                                 (rule-compile-error (e)
                                   (setf broken e)
                                   nil))
                       when c collect c)))
          ;; M1: the field reads the same on every path -- the rules of
          ;; this rule's stratum, its own name alone for a rule that
          ;; shares one with nobody.  Set once COMPILED exists, so
          ;; every refusal after the compile carries it; a rule refused
          ;; before that (disabled, no such family) has no stratum to
          ;; report.  The fixpoint path answers %RUN-STRATUM's own
          ;; report, which sets it the same way.
          (setf (rule-report-stratum report) names)
          (if (some #'%compiled-recursive-p (or others (list compiled)))
              (cond
                (broken (refuse :rule (rule-compile-error-reason broken)
                                broken))
                ;; Never %RUN-STRATUM without the rule that was asked
                ;; for: a stratum missing its own member is not a
                ;; smaller fixpoint, it is a wrong one.
                ((not (find (rule-spec-name spec) others
                            :key (lambda (c)
                                   (rule-spec-name
                                    (compiled-rule-spec c)))
                            :test #'string=))
                 (refuse :rule "rule is not runnable in this store"))
                (t
                 (setf report
                       (or (find (rule-spec-name spec)
                                 (%run-stratum graph others scope)
                                 :key #'rule-report-rule-name
                                 :test #'string=)
                           (progn
                             (refuse
                              :rule
                              "rule is not runnable in this store")
                             report)))))
            (let* ((family (graph-db.spacetime:claim-family-parent
                            (compiled-rule-family compiled)))
                   (goals (%all-time-goals compiled))
                   (spare (and (not history)
                               (eq :stated (rule-spec-extent-policy spec))
                               graph-db::*evaluation-instant*)))
              (handler-case
                  (flet ((evaluate ()
                           (let ((graph-db::*claim-scope* scope))
                             (%desired compiled graph report goals))))
                    (cond
                      ((and (%sequenced-rule-p compiled) (not history))
                       (%run-present-pass graph compiled report scope))
                      (foreign
                       (multiple-value-bind (desired order)
                           (%under-snapshots scope #'evaluate)
                         (%writing-conclusions (graph)
                           (%derive compiled graph report desired order
                                    :spare-ended-before spare))))
                      (t
                       (%writing-conclusions (graph)
                         (multiple-value-bind (desired order)
                             (evaluate)
                           (%derive compiled graph report desired order
                                    :spare-ended-before spare))))))
                (rule-run-refusal (c)
                  (refuse (rule-run-refusal-tag c)
                          (rule-run-refusal-text c) c))
                ;; Before PROLOG-ERROR, its superclass (recon A16, PF2).
                (graph-db:prolog-permission-error (c)
                  (refuse :rule (princ-to-string c) c))
                (graph-db:prolog-error (c)
                  (refuse (%budget-or-stopped c) (princ-to-string c) c))
                (graph-db.spacetime:missing-claim-identity-component (c)
                  (refuse family (princ-to-string c) c))
                ;; A derived link whose end has no node (GH #630).
                (graph-db.spacetime:unresolved-link-endpoint (c)
                  (refuse :link-endpoint (princ-to-string c) c))
                (graph-db:constraint-violation (c)
                  (refuse (%violation-family c) (princ-to-string c) c))
                (graph-db:query-precondition-error (c)
                  (refuse :rule (princ-to-string c) c))))))))
    ;; M4: on the recursive path REPORT is now %RUN-STRATUM's own, a
    ;; different object than the one made above -- this deliberately
    ;; overwrites ITS elapsed with the whole RUN-RULE call's, siblings'
    ;; compile included, not just the stratum's own run.
    (setf (rule-report-elapsed report)
          (/ (- (get-internal-real-time) start)
             (float internal-time-units-per-second 1.0d0)))
    report))

(defun run-rule (graph rule &key scope history)
  "Derive RULE afresh and reconcile the result with its previous
derivation (spec §7, ruling P10).  RULE is a RULE record, a RULE-SPEC,
or a name (stored first, then DEF-RULE).  SCOPE (spec §10) is the open
stores the body may read, GRAPH put first and once; the rule writes
GRAPH alone.  => RULE-REPORT.

NIL or (GRAPH) is S2 exactly: evaluation and reconcile in one
transaction.  With another store in SCOPE the body is evaluated BEFORE
the write transaction, under %UNDER-SNAPSHOTS, because a read-write
transaction refuses every read of another store (S3-P2, GH #53).  The
trap: that evaluation is not serialised against a premise committed
after its snapshots -- the next run sees such a premise, this one does
not.

A refusal of any kind -- compile, the rails, effects, a commit
constraint, a missing extent -- is reported, never signalled, and
unwinds the whole run so the previous derivation stands; an operator
error (no resource bound, no such rule, a SCOPE that is not a list of
open, keyword-named stores, a foreign store in SCOPE inside the
caller's transaction) signals.

A sequenced rule (COMPILED-RULE-SEQUENCED-P) is evaluated as of the
evaluation instant and reconciles only the base tuples whose \"holds
now\" changed; its ended runs stay.  HISTORY evaluates it over all time
and reconciles everything: a new rule on a store with a past, a new
version, the repair of last resort.  The trap: without HISTORY a change
confined to the past is not seen (docs/rules.md, derived validity
§4.1)."
  (let ((*history-pass* (and history t)))
    (%run-compiled-rule graph rule :scope scope :history history)))

;;; Every rule a store can run

(defun %runnable-spec-p (graph spec)
  "SPEC is one RUN-RULES considers: a stored rule always, a DEF-RULE only
where the store carries its family (ruling P8).  A def-rule the store
cannot run is skipped silently rather than reported -- it is not this
store's rule, and its text names types this schema does not have."
  (or (eq (rule-spec-source spec) :stored)
      (and (%graph-declares-p graph (rule-spec-family spec))
           (or (not (production-spec-p spec))
               (%graph-declares-p graph
                                  (production-spec-source-family spec))))))

(defun %strata-of (compiled-rules)
  "COMPILED-RULES grouped by stratum, input order kept inside and
between groups (first appearance).  Each group grows by splicing onto
its own tail, which already leaves it in input order -- an extra
per-group NREVERSE here would silently undo that (GH #333)."
  (let ((groups '()))
    (dolist (c compiled-rules (nreverse groups))
      (let ((key (compiled-rule-stratum c)))
        (let ((g (find key groups :key (lambda (grp)
                                         (compiled-rule-stratum
                                          (first grp)))
                                  :test #'equal)))
          (if g
              (setf (cdr (last g)) (list c))
              (push (list c) groups)))))))

(defun %stratum-reads (stratum)
  "The relations STRATUM's rules read outside the stratum, the ones
read under a NOT included: a negated read is a dependency like any
other, and the stratum deriving it must run FIRST or the negation
answers over an empty relation and derives what a second run then
sweeps (C2, spec §2, GH #333)."
  (let ((own (compiled-rule-stratum-relations (first stratum))))
    (remove-duplicates
     (loop for c in stratum
           append (set-difference
                   (union (compiled-rule-reads c)
                          (compiled-rule-negative-reads c)
                          :test #'string=)
                   own :test #'string=))
     :test #'string=)))

(defun %strata-order (compiled-rules)
  "COMPILED-RULES as strata, sorted so a stratum runs after EVERY
stratum deriving a relation it reads outside itself (spec §2); ties
keep input order.  Strata are the compiler's SCCs, so a pending set
always holds a ready one."
  (let ((pending (%strata-of compiled-rules))
        (done '()))
    (loop while pending do
      (let ((ready
              (find-if
               (lambda (s)
                 (every (lambda (r)
                          (notany
                           (lambda (o)
                             (and (not (eq o s))
                                  (member r (compiled-rule-stratum-relations
                                             (first o))
                                          :test #'string=)))
                           pending))
                        (%stratum-reads s)))
               pending)))
        (unless ready
          (error "RUN-RULES: no runnable stratum among ~S -- the ~
compiler's strata disagree with the reads."
                 (mapcar (lambda (s) (compiled-rule-stratum (first s)))
                         pending)))
        (setf pending (remove ready pending))
        (push ready done)))
    (nreverse done)))

(defun run-rules (graph &key scope history)
  "Every enabled rule GRAPH can run -- its stored rules, plus the
DEF-RULEs whose family it carries (ruling P8) -- in strata order (GH
#333): a stratum with a genuinely recursive rule (%COMPILED-RECURSIVE-P)
runs through %RUN-STRATUM to its fixpoint; any other stratum's rules
run one by one through RUN-RULE, in the stratum's input order, with
SCOPE (spec §10) normalised once here and passed to every one -- so a
scope that is not open stores signals even when no rule is runnable.
A rule that does not compile is reported :REFUSED and skipped; the
rest still run.  => the reports, the refused ones first and then the
rest in the order run.  Compile and the strata order stay
single-store, so a cycle through another store's rules is not
detected (S3-P5).  HISTORY is RUN-RULE's, for every sequenced rule."
  (let* ((scope (%normalize-scope graph scope))
         (reports '())
         (compiled '())
         (*history-pass* (and history t))
         (graph-db::*evaluation-instant*
           (or graph-db::*evaluation-instant*
               (graph-db.spacetime::%st-now)))
         ;; One run, one clock: a walk along a link (GH #630).
         (graph-db.spacetime:*claim-walk-instant*
           graph-db::*evaluation-instant*))
    ;; One scope and one edges cache for every rule compiled (#474).
    (let ((scope (rules-in-scope graph)))
      (with-edges-cache ()
        (dolist (spec scope)
          (when (%runnable-spec-p graph spec)
            (handler-case (push (compile-rule graph spec :others scope)
                                compiled)
              (rule-compile-error (c)
                (push (%make-rule-report
                       :rule-name (rule-spec-name spec)
                       :version (rule-spec-version spec)
                       :outcome :refused
                       :condition c
                       :refusals (list (cons :rule
                                             (rule-compile-error-reason c))))
                      reports)))))))
    (setf compiled (nreverse compiled))
    (dolist (stratum (%strata-order compiled))
      ;; SOME, not just the first rule: a genuine cycle's every member
      ;; individually meets %COMPILED-RECURSIVE-P (each reads something
      ;; the cycle derives), but a stratum can also hold unrelated
      ;; rules that merely derive the same relation (GH #333).
      (if (some #'%compiled-recursive-p stratum)
          (dolist (r (%run-stratum graph stratum scope)) (push r reports))
          (dolist (c stratum)
            (push (run-rule graph (compiled-rule-spec c) :scope scope
                                                         :history history)
                  reports))))
    ;; Forward mode's timers follow every full run (spec §5.2).
    (%schedule graph compiled nil)
    (nreverse reports)))

;;; Retiring a rule (#477)

(defun %family-named (name)
  "The claim family whose parent class is named NAME, a string compared
as a RULE record's FAMILY is, or NIL."
  (loop for f being the hash-values of graph-db.spacetime::*claim-families*
        when (string-equal name (symbol-name
                                 (graph-db.spacetime:claim-family-parent f)))
          return f))

(defun %retract-producer-claims (graph family producer)
  "Every current claim PRODUCER wrote into FAMILY (a parent class name)
retracted, inside the open transaction; how many."
  (let ((n 0))
    (dolist (c (graph-db.spacetime:claims-by-producer graph family producer)
               n)
      (when (graph-db.spacetime:claim-current-p c)
        (graph-db.spacetime:retract-claim c)
        (incf n)))))

(defun retire-rule (graph name)
  "Withdraw what the stored rule or stored production NAME concluded
(#477): in one transaction the record leaves scope -- a RULE is
disabled, a PRODUCTION record deleted, having no ENABLED -- and every
current claim its producer derived is retracted with that producer's
DERIVED-FROM records.  Retraction, never deletion: PREMISES-OF,
DEPENDENTS-OF and an :AS-OF read still see them.  A forward store
cascades from the commit as from any lost premise; the retired
production's own action hears no :LOST (docs/rules.md, Retiring a
rule).  A name with no stored rule or production signals.  => a
RULE-REPORT with :OUTCOME :RETIRED, SWEPT the claims and RECORDS the
provenance records retracted."
  (check-type name string)
  (let* ((rule (find-rule graph name))
         (production (and (null rule) (find-production graph name)))
         (record (or rule production)))
    (unless record
      (error "No stored rule or production named ~S in ~(~S~)."
             name (graph-db:graph-name graph)))
    (let ((family (if rule
                      (let ((f (%family-named (rule-family rule))))
                        (unless f
                          (error "Rule ~S's family ~S is not a claim ~
family in this image." name (rule-family rule)))
                        (graph-db.spacetime:claim-family-parent f))
                      'firing))
          (producer (if rule
                        (rule-producer name)
                        (format nil "production/~A" name)))
          (version (if rule (rule-version rule) (production-version record))))
      (graph-db:with-transaction (:graph graph)
        (if rule
            (let ((r (graph-db:copy rule)))
              (setf (rule-enabled r) nil)
              (graph-db:save r))
            (graph-db:mark-deleted record))
        (let ((claims (%retract-producer-claims graph family producer))
              (records (%retract-producer-claims graph 'derivation
                                                 producer)))
          (%make-rule-report :rule-name name :version version
                             :outcome :retired :swept claims
                             :records records))))))

;;; Forward evaluation (forward-rules design §4; rules/forward.lisp)

(defun %delta-touch (stratum delta)
  "How a commit's DELTA (relation -> list of (claim . weight)) touches
STRATUM: :FORWARD when every touch is on a bound positive read (a +1
runs the delta variants, a -1 the targeted re-derivation, §4.2), :FULL
when any touch is on a NOT or on a rule reading :ANY relation, NIL
when it reads nothing the delta names.  A recursive stratum touched by
a -1 is promoted to :FULL by the caller.  A touch on a NOT of a
sequenced rule, in a stratum with no recursive rule, is :FORWARD: its
blockers select tuples (derived validity §9, %BLOCKER-DELTA)."
  (let ((mode nil)
        (producers (%stratum-producers stratum))
        (recursive (some #'%compiled-recursive-p stratum)))
    (dolist (c stratum mode)
      (let ((reads (compiled-rule-reads c))
            (families (compiled-rule-family-reads c))
            (negative (compiled-rule-negative-reads c))
            (selects (and (not recursive)
                          (compiled-rule-sequenced-p c))))
        (loop for rel being the hash-keys of delta
                using (hash-value entries)
              do (let ((positive (or (eq reads :any)
                                     (member rel reads :test #'string=)
                                     ;; A family read wide (#469).
                                     (and families
                                          (some (lambda (e)
                                                  (member
                                                   (%claim-family-name
                                                    (car e))
                                                   families
                                                   :test #'string-equal))
                                                entries))))
                       (negated (or (eq negative :any)
                                    (member rel negative
                                            :test #'string=))))
                   (cond ((or (and negated (not selects))
                              (and positive (eq reads :any)))
                          (return-from %delta-touch :full))
                         ;; A lost claim this stratum itself derived
                         ;; (a hand retraction) is re-checked (§4.2).
                         ((or positive negated
                              (some (lambda (e)
                                      (and (minusp (cdr e))
                                           (member
                                            (graph-db.spacetime:claim-producer
                                             (car e))
                                            producers :test #'string=)))
                                    entries))
                          (setf mode :forward)))))))))

(defun %stratum-producers (stratum)
  (mapcar (lambda (c) (rule-producer (compiled-rule-spec c)))
          stratum))

(defun %claim-family-name (claim)
  "The lowercase name of CLAIM's family's parent class -- what a
RULE-SPEC's FAMILY and a family-wide read hold (#469) -- or NIL for a
node of no registered family."
  (loop for parent being the hash-keys
          of graph-db.spacetime::*claim-families*
        when (typep claim parent)
          return (%family-string parent)))

(defun %stratum-positive-reads (stratum)
  "(VALUES RELATIONS FAMILIES): the relations STRATUM's rules read
positively -- none is :ANY on the forward path -- and the families
they read wide (#469)."
  (values (remove-duplicates (loop for c in stratum
                                   for reads = (compiled-rule-reads c)
                                   when (listp reads) append reads)
                             :test #'string=)
          (remove-duplicates (loop for c in stratum
                                   append (compiled-rule-family-reads c))
                             :test #'string=)))

(defun %in-reads-p (claim rel relations families)
  "CLAIM, of relation REL, is read by RELATIONS or by a family in
FAMILIES read wide."
  (or (member rel relations :test #'string=)
      (and families
           (member (%claim-family-name claim) families
                   :test #'string-equal))))

(defun %positive-delta (delta relations &optional families)
  "DELTA's +1 claims under RELATIONS, or of a family in FAMILIES, as
the relation -> claims table RULE-DELTA/2 reads."
  (let ((table (make-hash-table :test 'equal)))
    (maphash (lambda (rel entries)
               (let ((claims (loop for (claim . w) in entries
                                   when (and (plusp w)
                                             (%in-reads-p claim rel
                                                          relations
                                                          families))
                                     collect claim)))
                 (when claims (setf (gethash rel table) claims))))
             delta)
    table))

(defun %negative-claims (delta relations producers &optional families)
  "DELTA's -1 claims under RELATIONS or of a family in FAMILIES, plus
those one of PRODUCERS derived whatever their relation."
  (loop for rel being the hash-keys of delta using (hash-value entries)
        append (loop for (claim . w) in entries
                     when (and (minusp w)
                               (or (%in-reads-p claim rel relations
                                                families)
                                   (member (graph-db.spacetime:claim-producer
                                            claim)
                                           producers :test #'string=)))
                       collect claim)))

(defun %blocker-delta (delta stratum)
  "DELTA's claims of either weight under the negative reads of
STRATUM's sequenced rules, as the relation -> claims table RULE-DELTA/2
reads: the blockers written, retracted or changed (derived validity
§9).  Empty when STRATUM has a recursive rule."
  (let ((table (make-hash-table :test 'equal)))
    (unless (some #'%compiled-recursive-p stratum)
      (let ((relations
              (loop for c in stratum
                    for negative = (compiled-rule-negative-reads c)
                    when (and (compiled-rule-sequenced-p c)
                              (listp negative))
                      append negative)))
        (maphash (lambda (rel entries)
                   (when (member rel relations :test #'string=)
                     (setf (gethash rel table) (mapcar #'car entries))))
                 delta)))
    table))

(defun %binding-goal (variable text)
  "VARIABLE is the value %KEY rendered as TEXT: the text, or the integer
it spells (#10024)."
  (let ((n (parse-integer text :junk-allowed t)))
    (if (and n (string= text (format nil "~D" n)))
        `(or (= ,variable ,text) (= ,variable ,n))
        `(= ,variable ,text))))

(defun %head-goals (compiled sns skey ons okey)
  "Goals binding COMPILED's head variables to one base tuple's
endpoints, so the body re-derives that tuple alone: one goal for each
variable, a literal term left to the head's own check.  A
THING-KEY-TERM binds its parts from the key split back; a key it cannot
have spelled gives a goal that fails (GH #649)."
  (let ((goals '())
        (bound '()))
    (labels ((fail () (push '(= 0 1) goals))
             (bind (term value)
               (cond ((thing-key-term-p term) (bind-parts term value))
                     ((and term (%variable-p term))
                      ;; As text: the body binds a namespace so too.
                      (bind-text term (%key value "an endpoint")))))
             (bind-text (variable text)
               (let ((seen (assoc variable bound)))
                 (cond ((null seen)
                        (push (cons variable text) bound)
                        (push (%binding-goal variable text) goals))
                       ((string/= text (cdr seen)) (fail)))))
             (bind-parts (term key)
               (let* ((parts (thing-key-term-parts term))
                      (values (%split-thing-key key (length parts))))
                 (if (and values
                          (every (lambda (part value)
                                   (or (%variable-p part)
                                       (string= part value)))
                                 parts values))
                     (mapc #'bind parts values)
                     (fail)))))
      (bind (compiled-rule-head-sns compiled) sns)
      (bind (compiled-rule-head-skey compiled) skey)
      (unless (compiled-rule-unary-p compiled)
        (bind (compiled-rule-head-ons compiled) ons)
        (bind (compiled-rule-head-okey compiled) okey)))
    goals))

(defun %head-binding-goals (compiled claim)
  "%HEAD-GOALS for CLAIM's endpoints: the body re-derives that one
identity."
  (let ((binary (not (compiled-rule-unary-p compiled))))
    (%head-goals
     compiled
     (graph-db.spacetime:claim-subject-namespace claim)
     (graph-db.spacetime:claim-subject-key claim)
     (and binary (graph-db.spacetime:claim-object-namespace claim))
     (and binary (graph-db.spacetime:claim-object-key claim)))))

(defun %current-tuple-keys (graph compiled tuples)
  "The dedupe key of every current claim COMPILED's producer holds under
one of the base tuples TUPLES (%BASE-TUPLE-KEY), as an EQUAL table of
true.  One read a subject, however many of its tuples are asked for."
  (let ((wanted (make-hash-table :test 'equal))
        (subjects (make-hash-table :test 'equal))
        (keys (make-hash-table :test 'equal)))
    (dolist (tuple tuples)
      (setf (gethash tuple wanted) t
            (gethash (subseq tuple 0 3) subjects) t))
    (loop for subject being the hash-keys of subjects
          do (%map-producer-claims
              (lambda (c key)
                (when (and (graph-db.spacetime:claim-current-p c)
                           (gethash (butlast key) wanted))
                  (setf (gethash key keys) t)))
              graph compiled subject))
    keys))

(defun %derive-tuples (graph compiled report tuples)
  "The tuple reconcile's evaluation (derived validity §4): each base
tuple of TUPLES re-derived with its head bound, over all time
(%ALL-TIME-GOALS), its solutions merged into runs (%DESIRED).  Reads
under the ambient *CLAIM-SCOPE*.  Sets REPORT's inference count to the
tuples' sum and adds to its disjoint count.
=> (VALUES DESIRED ORDER)."
  (let ((desired (make-hash-table :test 'equal))
        (order '())
        (tail nil)
        (goals (%all-time-goals compiled))
        (inferences 0)
        (disjoint (rule-report-disjoint-premises report)))
    (graph-db::with-claim-files
      (dolist (tuple tuples)
        (destructuring-bind (sns skey rel ons okey) tuple
          (declare (ignore rel))
          (multiple-value-bind (table keys)
              (%desired compiled graph report
                        (append (%head-goals compiled sns skey ons okey)
                                goals))
            (incf inferences (rule-report-inferences report))
            (incf disjoint (rule-report-disjoint-premises report))
            (multiple-value-bind (head new-tail)
                (%merge-desired desired order tail table keys)
              (setf order head
                    tail new-tail))))))
    (setf (rule-report-inferences report) inferences
          (rule-report-disjoint-premises report) disjoint)
    (values desired order)))

(defun %write-tuples (graph compiled report tuples desired order)
  "The tuple reconcile's write, inside the caller's transaction:
DESIRED/ORDER (%DERIVE-TUPLES) against every current claim the producer
holds for TUPLES, each a candidate for retraction; one
%RECONCILE-CLAIMS and one %RECONCILE-PROVENANCE over them all, the
records of every run that stands reconciled in full.  Counts on
REPORT.  => the (dedupe key . claim) alist now standing."
  (let ((sweep (%current-tuple-keys graph compiled tuples)))
    ;; Each run was re-derived whole, so DESIRED names all its
    ;; premises: a claim re-opened here has its records pruned too.
    (dolist (key order)
      (setf (gethash key sweep) t))
    (multiple-value-bind (standing swept)
        (%reconcile-claims compiled graph report desired order
                           :sweep-keys sweep
                           ;; Fresh per attempt (#457 spec §3).
                           :existing (%lazy-existing graph compiled))
      (%reconcile-provenance compiled graph desired standing
                             :sweep-keys sweep :swept swept)
      standing)))

(defun %reconcile-tuple-set (graph compiled report tuples)
  "The tuple reconcile (derived validity §4), inside the caller's
transaction and reading GRAPH alone: %DERIVE-TUPLES, then
%WRITE-TUPLES.  => the (dedupe key . claim) alist now standing."
  (let ((graph-db::*claim-scope* (list graph)))
    (multiple-value-bind (desired order)
        (%derive-tuples graph compiled report tuples)
      (%write-tuples graph compiled report tuples desired order))))

(defun %held-now-tuples (graph compiled instant report)
  "The base tuples of COMPILED's producer's current claims in GRAPH
whose validity contains INSTANT, each with its claim's rule version:
an EQUAL hash of tuple -> version.  Through the head's relation when the
head's subject namespace is a literal, so the validity index answers
outside a transaction; else CLAIMS-BY-PRODUCER, which grows with the
producer's history (derived validity §4.2).  Call it inside the
selection's snapshot.  Sets REPORT's inference count to its own."
  (let* ((family (compiled-rule-family compiled))
         (parent (graph-db.spacetime:claim-family-parent family))
         (producer (rule-producer (compiled-rule-spec compiled)))
         (sns (compiled-rule-head-sns compiled))
         (graph-db::*claim-scope* (list graph))
         (claims
           (if (keywordp sns)
               (let ((?c (make-symbol "?%HELD"))
                     (?k (make-symbol "?%HELD-KEY"))
                     (?ons (make-symbol "?%HELD-ONS"))
                     (?ok (make-symbol "?%HELD-OKEY")))
                 (mapcar
                  #'first
                  (%solutions
                   compiled graph report
                   (list (list 'graph-db::claim ?c parent
                               (graph-db::%keyword-string sns) ?k
                               (compiled-rule-relation compiled)
                               ?ons ?ok)
                         (list 'graph-db::claim-current ?c)
                         (list 'graph-db::claim-valid-at ?c
                               (graph-db::%instant-string instant))
                         (list 'graph-db::claim-producer ?c producer))
                   (list ?c))))
               (let ((probe (graph-db.spacetime:make-instant
                             (graph-db.spacetime:exact-bound instant))))
                 (setf (rule-report-inferences report) 0)
                 (remove-if-not
                  (lambda (c)
                    (and (graph-db.spacetime:claim-current-p c)
                         (graph-db.spacetime::%claim-validity-touches-p
                          c probe)))
                  (graph-db.spacetime:claims-by-producer
                   graph parent producer)))))
         (held (make-hash-table :test 'equal)))
    (dolist (c claims held)
      (let ((tuple (butlast (%existing-key c family))))
        (unless (nth-value 1 (gethash tuple held))
          (setf (gethash tuple held)
                (graph-db.spacetime:claim-rule-version c)))))))

(defun %run-present-pass (graph compiled report scope)
  "The plain full pass of a sequenced rule (derived validity §4, §8.2).
Selection, under SCOPE's snapshots and opening no transaction: the base
tuples the body derives as of the evaluation instant, and the ones the
producer holds a current claim for at it.  A tuple on one side only,
or on both under another rule version, gets a tuple reconcile; the
rest are left alone and counted KEPT.  Inside a caller's transaction
the selection reads through it.  The trap: a change confined to the
past, or to when a present run will end, is not seen (§4.1,
docs/rules.md).  => REPORT."
  (let* ((foreign (rest scope))
         (instant graph-db::*evaluation-instant*)
         (version (rule-spec-version (compiled-rule-spec compiled)))
         (now-tuples '())
         (held nil)
         (selecting 0))
    (flet ((select ()
             (let ((graph-db::*claim-scope* scope))
               (setf now-tuples
                     (remove-duplicates
                      (mapcar #'butlast
                              (nth-value
                               1 (%desired compiled graph report
                                           (%as-of-goals compiled
                                                         instant))))
                      :test #'equal :from-end t)))
             (setf selecting (rule-report-inferences report)
                   held (%held-now-tuples graph compiled instant
                                          report))
             (incf selecting (rule-report-inferences report))))
      (if graph-db::*transaction*
          (select)
          (%under-snapshots scope #'select)))
    (let* ((now-set (make-hash-table :test 'equal))
           (alone 0)
           (todo '()))
      (dolist (tuple now-tuples)
        (setf (gethash tuple now-set) t))
      (dolist (tuple now-tuples)
        (multiple-value-bind (held-version held-p) (gethash tuple held)
          (if (and held-p (equal version held-version))
              (incf alone)
              (push tuple todo))))
      (setf todo (nreverse todo))
      ;; The held-only tuples in a fixed order: hash order is not one.
      (let ((gone '()))
        (maphash (lambda (tuple held-version)
                   (declare (ignore held-version))
                   (unless (gethash tuple now-set)
                     (push tuple gone)))
                 held)
        (setf todo
              (append todo
                      (sort gone #'string<
                            :key (lambda (tuple)
                                   (format nil "~{~S~^ ~}" tuple))))))
      (setf (rule-report-disjoint-premises report) 0
            (rule-report-inferences report) 0)
      (flet ((reset ()
               (setf (rule-report-derived report) 0
                     (rule-report-kept report) 0
                     (rule-report-swept report) 0)
               (%reset-changes)))
        (cond ((null todo))
              (foreign
               (multiple-value-bind (desired order)
                   (%under-snapshots
                    scope
                    (lambda ()
                      (let ((graph-db::*claim-scope* scope))
                        (%derive-tuples graph compiled report todo))))
                 (%writing-conclusions (graph)
                   (reset)
                   (%write-tuples graph compiled report todo
                                  desired order))))
              (t
               (%writing-conclusions (graph)
                 (reset)
                 (setf (rule-report-disjoint-premises report) 0)
                 (%reconcile-tuple-set graph compiled report todo)))))
      (incf (rule-report-kept report) alone)
      (incf (rule-report-inferences report) selecting)
      report)))

(defun %rederive-claims (graph compiled report claims)
  "%REDERIVE-DEPENDENTS' work for a rule that does not merge, inside
its transaction: each of CLAIMS re-derived with its head bound and
reconciled under its own dedupe key."
  (let ((family (compiled-rule-family compiled))
        (desired (make-hash-table :test 'equal))
        (order '())
        (tail nil)
        (sweep (make-hash-table :test 'equal))
        (inferences 0)
        (graph-db::*claim-scope* (list graph)))
    (graph-db::with-claim-files
      (dolist (c claims)
        (setf (gethash (%existing-key c family) sweep) t)
        (multiple-value-bind (table keys)
            (%desired compiled graph report
                      (append (%head-binding-goals compiled c)
                              (compiled-rule-goals compiled)))
          (incf inferences (rule-report-inferences report))
          (multiple-value-bind (head new-tail)
              (%merge-desired desired order tail table keys)
            (setf order head
                  tail new-tail)))))
    (setf (rule-report-inferences report) inferences)
    (multiple-value-bind (standing swept)
        (%reconcile-claims compiled graph report desired order
                           :sweep-keys sweep
                           ;; Fresh per attempt: a retry must not
                           ;; reuse what a failed one resolved (#457
                           ;; spec §3).
                           :existing (%lazy-existing graph compiled))
      (%reconcile-provenance compiled graph desired standing
                             :sweep-keys sweep :swept swept))))

(defun %rederive-dependents (graph compiled claims)
  "Spec §4.2 case (a), the targeted path: each of CLAIMS -- derived
claims of COMPILED's producer that cite a retracted premise, or are
themselves retracted -- re-derived with its head bound, then kept
(re-opened when retracted), or retracted when nothing supports it
now; provenance reconciled for these claims alone (:SWEEP-KEYS).  For
a merging rule the claims only name their base tuples, each reconciled
whole (%RECONCILE-TUPLE-SET, derived validity §4).  One transaction; a
refusal is reported as RUN-RULE reports one.  => RULE-REPORT with PATH
:TARGETED."
  (let* ((spec (compiled-rule-spec compiled))
         (family (compiled-rule-family compiled))
         (report (%make-rule-report :rule-name (rule-spec-name spec)
                                    :version (rule-spec-version spec)
                                    :stratum (compiled-rule-stratum
                                              compiled)
                                    :path :targeted))
         (start (get-internal-real-time)))
    (flet ((refuse (tag text &optional condition)
             (setf (rule-report-outcome report) :refused
                   (rule-report-derived report) 0
                   (rule-report-kept report) 0
                   (rule-report-swept report) 0
                   (rule-report-condition report) condition
                   (rule-report-refusals report) (list (cons tag text)))))
      (handler-case
          (%writing-conclusions (graph)
            (setf (rule-report-derived report) 0
                  (rule-report-kept report) 0
                  (rule-report-swept report) 0
                  (rule-report-disjoint-premises report) 0)
            (%reset-changes)
            (if (%merging-rule-p compiled)
                (%reconcile-tuple-set
                 graph compiled report
                 (remove-duplicates
                  (mapcar (lambda (c)
                            (butlast (%existing-key c family)))
                          claims)
                  :test #'equal :from-end t))
                (%rederive-claims graph compiled report claims)))
        (rule-run-refusal (c)
          (refuse (rule-run-refusal-tag c) (rule-run-refusal-text c) c))
        (graph-db:prolog-permission-error (c)
          (refuse :rule (princ-to-string c) c))
        (graph-db:prolog-error (c)
          (refuse (%budget-or-stopped c) (princ-to-string c) c))
        (graph-db.spacetime:missing-claim-identity-component (c)
          (refuse (graph-db.spacetime:claim-family-parent family)
                  (princ-to-string c) c))
        (graph-db.spacetime:unresolved-link-endpoint (c)
          (refuse :link-endpoint (princ-to-string c) c))
        (graph-db:constraint-violation (c)
          (refuse (%violation-family c) (princ-to-string c) c))
        (graph-db:query-precondition-error (c)
          (refuse :rule (princ-to-string c) c))))
    (setf (rule-report-elapsed report)
          (/ (- (get-internal-real-time) start)
             (float internal-time-units-per-second 1.0d0)))
    report))

(defun %targeted-reports (graph stratum lost)
  "The targeted path over LOST, the -1 claims touching STRATUM's
positive reads: for each rule, the claims it derived that cite one of
them (DEPENDENTS-OF, filtered to the rule's producer) plus any of LOST
the rule itself produced -- a hand-retracted derived claim, re-checked
and re-opened when still supported (Review Focus 2).  => one report
per rule with something to re-derive."
  (let ((reports '()))
    (dolist (c stratum (nreverse reports))
      (let* ((producer (rule-producer (compiled-rule-spec c)))
             (seen (make-hash-table :test 'equalp))
             (claims '()))
        (flet ((take (d)
                 (when (and (string= producer
                                     (graph-db.spacetime:claim-producer d))
                            (not (gethash (graph-db:id d) seen)))
                   (setf (gethash (graph-db:id d) seen) t)
                   (push d claims))))
          (dolist (p lost)
            (take p)
            (mapc #'take (dependents-of graph p))))
        (when claims
          (multiple-value-bind (report changes)
              (%call-collecting-changes
               (lambda () (%rederive-dependents graph c (nreverse claims))))
            (%note-changes changes)
            (push report reports)))))))

(defun %merge-delta (delta changes)
  "DELTA plus CHANGES, a list of (claim . weight), each under its
claim's relation; a fresh table."
  (let ((table (make-hash-table :test 'equal)))
    (maphash (lambda (rel entries) (setf (gethash rel table) entries))
             delta)
    (dolist (change changes table)
      (push change (gethash (graph-db.spacetime:claim-relation
                             (car change))
                            table)))))

(defun run-forward-strata (graph compiled-rules delta)
  "One forward step over COMPILED-RULES for DELTA, a commit's claim
writes as CLAIM-DELTA renders them (forward-rules design §4.3): strata
in dependency order, each one DELTA touches run -- the -1 claims
through the targeted path (%TARGETED-REPORTS, §4.2 case a), the +1
claims through %RUN-STRATUM with them as the delta, when every touch is
on a positive read; the full path (RUN-RULE, or %RUN-STRATUM for a
recursive stratum) for a NOT, an unbound read or a recursive stratum
that lost a premise (§4.2 cases b and c) -- and what a stratum derived,
re-opened or retracted joins the delta the later strata see.  A
refused stratum contributes nothing.  Each stratum commits its own
transaction, as RUN-RULES does; those commits are hidden from the
post-commit hook.  => the RULE-REPORTs, in the order run."
  (let ((reports '())
        (pending delta)
        (all-changes '())
        (scope (%normalize-scope graph nil))
        (*forward-hook-suppressed* t))
    (dolist (stratum (%strata-order compiled-rules)
                     (progn
                       ;; §7: the agenda, after the strata, outside the
                       ;; suppression so an action's commit queues.
                       (when (and *agenda-runner* all-changes)
                         (let ((*forward-hook-suppressed* nil))
                           (funcall *agenda-runner* graph compiled-rules
                                    (nreverse all-changes))))
                       (nreverse reports)))
      (multiple-value-bind (reads families)
          (%stratum-positive-reads stratum)
        (let* ((mode (%delta-touch stratum pending))
               (lost (and (eq mode :forward)
                          (%negative-claims pending reads
                                            (%stratum-producers stratum)
                                            families))))
          ;; §4.2 case (b): a recursive stratum that lost a premise
          ;; re-runs in full; provenance cannot bound a closure's loss.
          (when (and lost (some #'%compiled-recursive-p stratum))
            (setf mode :full))
          (when mode
            (let* ((*forward-changes* '())
                   (rs (flet ((unit (fn)
                                ;; Each retried unit under its own list.
                                (multiple-value-bind (v changes)
                                    (%call-collecting-changes fn)
                                  (%note-changes changes)
                                  v)))
                         (ecase mode
                           (:forward
                            (let ((positive (%positive-delta pending reads
                                                             families))
                                  (blockers (%blocker-delta pending
                                                            stratum)))
                              (append
                               (%targeted-reports graph stratum lost)
                               (when (or (plusp (hash-table-count
                                                 positive))
                                         (plusp (hash-table-count
                                                 blockers)))
                                 (mapc (lambda (r)
                                         (setf (rule-report-path r)
                                               :forward))
                                       (unit (lambda ()
                                               (%run-stratum
                                                graph stratum scope
                                                :forward-delta positive
                                                :blocker-delta
                                                blockers))))))))
                           (:full
                            (mapc (lambda (r)
                                    (setf (rule-report-path r) :full))
                                  (if (some #'%compiled-recursive-p stratum)
                                      (unit (lambda ()
                                              (%run-stratum graph stratum
                                                            scope)))
                                      (mapcar (lambda (c)
                                                (unit
                                                 (lambda ()
                                                   (%run-compiled-rule
                                                    graph c))))
                                              stratum))))))))
              (dolist (r rs) (push r reports))
              (unless (some (lambda (r)
                              (eq (rule-report-outcome r) :refused))
                            rs)
                (setf pending (%merge-delta pending *forward-changes*))
                (setf all-changes
                      (append (reverse *forward-changes*) all-changes)))
              (%schedule graph stratum
                         (%positive-delta pending reads families)))))))))

;;; Provenance reads (spec §9)

(defun %claim-by-identity-key (graph key)
  "The claim KEY names, a current one over a retracted one; NIL when
nothing in the store has that identity now.  The claim layer's
(GH #632)."
  (graph-db.spacetime:claim-by-identity-key graph key))

(defun premises-of (graph claim &key (scope (list graph)))
  "The claims CLAIM was derived from (spec §9): the far ends of its
DERIVED-FROM edges, a retracted record's included, and each record of a
premise elsewhere resolved in the store its METHOD names, when that
store is in SCOPE -- dropped otherwise, never looked for in GRAPH: fewer
premises, never wrong ones (S3-P4).  Trap: a foreign store in SCOPE is
read here, so call this OUTSIDE a transaction -- inside one it is an
operator error, not a report (GH #53, S3-F1)."
  (%check-no-foreign-read-in-transaction
   "PREMISES-OF" (remove graph scope))
  (let* ((edge-premises
           (let ((graph-db:*edge-liveness-only* t))
             (remove nil
                     (mapcar
                      (lambda (e)
                        (graph-db.spacetime:claim-endpoint e :object))
                      (remove-if-not
                       (lambda (e)
                         (and (typep e 'graph-db:edge)
                              (string= "derived-from"
                                       (graph-db.spacetime:claim-relation e))))
                       (graph-db.spacetime:node-claims claim
                                                       :role :subject))))))
         (records (graph-db.spacetime:claims-touching
                   graph 'derivation :claim
                   (graph-db.spacetime:claim-identity-key claim)
                   :role :subject :relation "derived-from"))
         (elsewhere-premises
           (remove nil
                   (mapcar
                    (lambda (r)
                      (when (eq :claim-elsewhere
                                (graph-db.spacetime:claim-object-namespace r))
                        (let* ((name (graph-db.spacetime:claim-method r))
                               (store (and name
                                           (find name scope :key #'%store-name
                                                            :test #'string=))))
                          (when store
                            (%claim-by-identity-key
                             store (graph-db.spacetime:claim-object-key r))))))
                    records))))
    (append edge-premises elsewhere-premises)))

(defun %claim-gone-p (graph claim)
  "True when CLAIM is deleted in GRAPH.  Asked of the store, not of the
object: a commit's delta names a deleted claim by its old version, on
which DELETED-P is false (rules/delta.lisp)."
  (let* ((id (graph-db:id claim))
         (head (or (graph-db:lookup-vertex id :graph graph)
                   (graph-db:lookup-edge id :graph graph))))
    (or (null head) (graph-db:deleted-p head))))

(defun %dependents-of-deleted (graph claim)
  "The claims whose DERIVED-FROM edges end at CLAIM, a deleted premise:
those edges went with it in its transaction, the only way it could go
(GH #636, answer 4), and the forward step still asks what rested on it."
  (let ((class (graph-db.spacetime:claim-link-class 'derivation
                                                    "derived-from")))
    (when class
      (remove nil
              (mapcar (lambda (e)
                        (graph-db:lookup-edge-end (graph-db:from e)
                                                  :graph graph))
                      (graph-db:incoming-edges claim :graph graph
                                                     :edge-type class
                                                     :include-deleted-p t))))))

(defun dependents-of (graph claim &key current)
  "Every derived claim whose provenance names CLAIM (spec §9): incoming
DERIVED-FROM edges plus :CLAIM-ELSEWHERE records naming CLAIM's key."
  (let* ((edge-deps
           (if (%claim-gone-p graph claim)
               (%dependents-of-deleted graph claim)
               ;; Past the holds-now test: a retracted record still
               ;; names its dependent, as a key record always did.
               (let ((graph-db:*edge-liveness-only* t))
                 (remove nil
                         (mapcar
                          (lambda (e)
                            (graph-db.spacetime:claim-endpoint e :subject))
                          (remove-if-not
                           (lambda (e)
                             (and (typep e 'graph-db:edge)
                                  (string= "derived-from"
                                           (graph-db.spacetime:claim-relation
                                            e))))
                           (graph-db.spacetime:node-claims
                            claim :role :object)))))))
         (records (graph-db.spacetime:claims-touching
                   graph 'derivation :claim-elsewhere
                   (graph-db.spacetime:claim-identity-key claim)
                   :role :object :relation "derived-from"))
         (rec-deps (remove nil
                           (mapcar
                            (lambda (r)
                              (%claim-by-identity-key
                               graph
                               (graph-db.spacetime:claim-subject-key r)))
                            records)))
         (claims (append edge-deps rec-deps)))
    (if current
        (remove-if-not #'graph-db.spacetime:claim-current-p claims)
        claims)))
