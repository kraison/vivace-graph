# Ended periods stay current (#509, unit 3): implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use
> superpowers:subagent-driven-development (recommended) or
> superpowers:executing-plans to implement this plan task-by-task.
> Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** a derived claim whose period has ended stays believed, with
a closed end, and a full pass reads the present instead of a
relation's whole history.

**Architecture:** `compile-rule` marks a rule **sequenced** or says
why not. For a sequenced rule the body has three readings, each a
goal list built from the compiled one: *over all time* (loss
thresholds dropped, so they only bound the end), *as of an instant*
(every temporal claim goal restricted to that instant), and as
written. The tuple reconcile and the delta variants read over all
time; a plain full pass selects, as of the evaluation instant, the
base tuples whose "holds now" changed and tuple-reconciles only
those; `:history t` evaluates over all time with the full sweep.
`claim-valid-now/1` is the reader's "holds now", recorded as a gain
and a loss threshold.

**Tech stack:** Common Lisp (SBCL to verify), FiveAM. No library
change: `cl-temporal-extent` stays at 0.4.0.

**Spec:** `docs/superpowers/specs/2026-12-01-derived-claim-validity-design.md`,
§4, §8, and the U3 lines of §11 and §15. Unit 4 gets its own plan.

## Global constraints

- Branch `ended-periods-509` from `experiment`, in
  `.worktrees/ended-periods-509`. One commit per task. No push and
  no merge without Kevin's word.
- Lisp: spaces only, 80 columns hard, terse comments that point at
  the spec section.
- Tests: one with `tests/rules/run-test.sh TEST-NAME`, the suite
  with `tests/rules/run-test.sh RULES-SUITE`, both under
  `XDG_CACHE_HOME=$HOME/.cache/vg-ended-509`. Never the full
  repository suite by hand.
- **No test may depend on today's date.** A test of a plain full
  pass binds `graph-db::*evaluation-instant*` (the helper `seq-at`,
  Task 3). A forward step always reads the real clock, so a forward
  test uses periods that ended in 2026 or are open, or short
  offsets from the real clock as the threshold tests do.
- New names in `tests/rules/` start `seq-` (Tasks 3 to 5) or
  `valid-now-` (Task 2); `rg` finds no earlier use of a new name.
  Local variables are named plainly.
- **Scope.** A rule is *sequenced* when `compile-rule` says so
  (Task 3) and its stratum is not recursive at run time
  (`*merging-suspended*`). Every other rule behaves exactly as
  before, with one exception the spec names: a `:stated` rule's
  plain full pass spares ended runs (Task 4).
- **Existing tests.** One edit is allowed without being named here:
  a test that fails only because a plain pass no longer derives a
  period that ended before the evaluation instant gets `:history t`
  on its `run-rule`, `run-rules` or `enable-forward-rules` call, and
  nothing else. Known: the from-scratch tests of
  `tests/rules/union-tests.lisp`, the `host-version` tests of
  `tests/rules/run-tests.lisp` and `tests/rules/scope-tests.lisp`.
  Every test so edited is listed in the hand back. Any other
  failing test is reported, not edited, unless a task names it.
- Public repository: nothing about who consumes the engine. The
  measured store is "a copy of a 940,000-claim store"; its scripts
  live outside this repository.
- **Who runs what.** Tasks 2, 3 and the bench and documents of
  Tasks 1 and 6 are well specified and go to workers. Tasks 4 and 5
  are written in the session and read by a reviewer worker, as unit
  2's Task 3 was. The measured-store steps are the session's.

## Calls this plan makes

The spec leaves these open or says otherwise; each is Claude's and
stands until Kevin corrects it.

1. **A tuple that holds now on both sides is reconciled when its
   claim carries another rule version** (spec §4: "left alone, apart
   from the rule-version refresh"). A new version may derive another
   period, so stamping the version on the old period would be a
   claim the rule never made. The reconcile is bounded by the
   present.
2. **A plain pass does not notice a change to when a present run
   will end** (a premise's open end closed at a future instant).
   Both sides hold now, so the tuple is left alone until that end
   passes; forward mode and `:history t` see it at once. This is
   §4.1's rule applied to the future, and is documented with it.
3. **A plain pass schedules timers from the present.** For a
   sequenced rule the scheduler reads the body as of the evaluation
   instant, not over all time (G5). A premise whose validity starts
   in the future gets its gain timer from its own commit, from
   `:history t`, or from the first pass after it starts.
4. **Loss timers of a sequenced rule are no longer scheduled**
   (spec §14 leaves it to the builder).
5. **A timer is due when the clock is strictly past its instant.**
   Validity is a closed interval, so at its last instant a claim is
   still valid; a loss timer for `claim-valid-now/1` that fired at
   exactly that instant would change nothing and never fire again
   (a whole-second clock makes this likely on ECL).
6. **`claim-valid-now/1` is open to free text,** unlike `now/1`: it
   is the goal spec §11 tells an existing reader to use, and it
   exposes no instant as a fact. It does not take the validity
   route; a reader that needs the index writes `claim-valid-at/2`
   with the instant.
7. **A rule whose body says `claim-valid-now/1` is not sequenced:**
   its author asked for the present, and it is retracted when the
   premise's validity ends, as today.
8. **Under `:stated` a `now` comparison stays a test** (spec §6,
   §8.6). So a stated rule that keeps a loss test is retracted at
   the flip in forward mode and by `:history t`, and spared by a
   plain pass. Pinned in Task 4 and documented: state the period
   instead.
9. **`kept` on a plain pass's report** counts the claims of the
   tuples left alone plus what the tuple reconciles kept.

## Review focus

Inputs the spec implies and no acceptance line names, most likely
first. Each has its test in the task named.

1. `run-rule` on a sequenced rule called inside the caller's own
   transaction: the validity index answers nothing there, so the
   selection must still give the same derivation by the slower
   route. Task 4.
2. A premise in another store of a `:scope`: the tuple reconcile of
   a full pass must read it, where unit 2's read the own store
   only. Task 4.
3. A body with an "open only" filter (`(claim-valid-to ?p nil)`):
   over all time it still restricts, so the conclusion is retracted
   when the premise closes instead of closed. Not an error; the
   compile result is still "sequenced". Pinned and documented in
   Task 4, so nobody takes it for a defect.
4. A premise edited so that it ended in the past, under a loss
   threshold whose flip has passed, in forward mode: the delta
   variant must not test the clock, or the closed run is never
   derived. Task 5.
5. A loss timer whose instant equals the clock's reading (call 5).
   Task 2.

---

### Task 1: the before cases

**Files:**
- Modify: `tests/perf/rules-bench.lisp`, `docs/perf-baselines.md`

**Interfaces:**
- Produces: `bench-sequenced-full-pass` and
  `bench-sequenced-forward-step`, run by `tests/perf/run-bench.sh`,
  recording `seq-full-N`, `seq-again-N` and `seq-step-N` in
  milliseconds for N = 0, 1,000 and 10,000.

- [ ] **Step 1: the bench**, on the union bench's store
  (`with-perf-union-graph`, family `pu-claim`; read its helpers
  first). The rule "up" of that bench with `(claim-current ?p)` on
  its premise. The store holds 100 apps with one open deployment
  each, plus N deployments of other apps that ended in 2021.
  `seq-full-N`: `run-rule` from scratch. `seq-again-N`: the same
  call again. `seq-step-N`: with forward mode on, one commit that
  closes one open deployment at a past instant, and its step. Each
  the median of five, on a fresh store per figure.
- [ ] **Step 2: record the before rows** on `linux-xen-1` at this branch's
  base commit, in `docs/perf-baselines.md` in the form the #509
  entry there uses, saying the unit's code is not yet in.
- [ ] **Step 3 (session): the measured store's before rows**, on a
  fresh copy of the copy, at the base commit: the three-way join of
  spec §10 in the temporal family, from scratch and again; the
  run `enable-forward-rules` makes; one change and its forward step
  for a clock rule, a `:stated` rule and the join's first relation.
  The figures go to #509 and, with Task 6's, into spec §10.
- [ ] **Step 4: commit:**
  `rules bench: a full pass and a step against closed history (#509)`.

---

### Task 2: `claim-valid-now/1`

**Files:**
- Modify: `rules/facts.lisp` (the functor, beside
  `claim-valid-at/2`), `rules/compile.lisp` (`%thresholds`,
  `compile-rule`), `rules/standing.lisp` (the class list),
  `rules/thresholds.lisp` (`%timer-loop`, new `%timer-due-p`),
  `graph-db.asd` (`(:file "valid-now-tests")` after `"union-tests"`)
- Create: `tests/rules/valid-now-tests.lisp`

**Interfaces:**
- Produces:
  - `claim-valid-now/1` `(?c)`: true when `*evaluation-instant*`,
    or `%st-now` when it is unbound, is inside `?c`'s validity, by
    `claim-valid-at/2`'s own test. A claim with no extent, and an
    unbound `?c`, fail. Class `:clock` in
    `*standing-query-functor-classes*`. Not in
    `*prolog-rule-only-predicates*`.
  - In a rule or production body, each top-level
    `(claim-valid-now ?p)` adds two entries to
    `compiled-rule-thresholds`, both with that goal as their GOAL:
    `(goal :gain ?p "CLAIM-VALID-FROM" nil ?from)` and
    `(goal :loss ?p "CLAIM-VALID-TO" nil ?to)`. `?from` and `?to`
    are fresh uninterned variables (as `%guard-production` makes
    `?%C`), bound by `(claim-valid-from ?p ?from)` and
    `(claim-valid-to ?p ?to)` goals the compiler puts directly
    after the goal. They are in `compiled-rule-vars` and not in
    `compiled-rule-body-vars`. An unbounded edge binds NIL and
    gives no flip instant, as `%solution-extent` and
    `%schedule-rule` already read a NIL.
  - Refused at compile, naming the goal: `claim-valid-now` on a
    variable that is not a premise's `?c`; `claim-valid-now`
    anywhere but the top level of the body.
  - `(%timer-due-p instant now) => boolean`: true when NOW is
    strictly after INSTANT. `%timer-loop` pops a timer only when it
    is due, and otherwise waits `(max wait 0.001)` seconds.

- [ ] **Step 1: write the failing tests.** Fixture: `union-deploy`
  (`tests/rules/union-tests.lisp`).
  - `valid-now-is-true-inside-the-validity`: web on h1 from
    2026-02-01, open; api on h2 over [2026-02-01, 2026-03-31]; db
    on h3 from 2099-01-01. `(claim ?c rtt-claim "app" ?a
    "deployed-on" ?ons ?h) (claim-valid-now ?c)` answers web and
    api with `*evaluation-instant*` at 2026-03-01, web alone at
    2026-06-01. An `rt-claim` with no extent never answers.
  - `valid-now-is-admitted-in-free-text`: the same text through
    `graph-db.query:run-guarded-prolog` answers a row.
  - `valid-now-compiles-to-a-gain-and-a-loss`: a rule whose body is
    the deployed-on goal, `(claim-current ?p)` and
    `(claim-valid-now ?p)`: two threshold entries, directions
    `(:gain :loss)`, sources `("CLAIM-VALID-FROM" "CLAIM-VALID-TO")`,
    claim variable `?p` in both, and neither bound variable in
    `compiled-rule-body-vars`.
  - `valid-now-is-refused-off-a-premise`: `(claim-valid-now ?x)`
    with `?x` no premise, and `(not (claim-valid-now ?p))`: each a
    `rule-compile-error` whose reason contains `claim-valid-now`.
  - `valid-now-a-production-hears-lost-at-a-known-end` (spec §15):
    a production over the deployed-on goal, `(claim-current ?p)`
    and `(claim-valid-now ?p)`, action `(note-firing ...)`, forward
    mode on. Commit one deployment valid from one second before the
    real clock to one second after it: `(:added)` at once and
    `:timers` 1. Within three seconds `(:added :lost)`. The
    deployment is still current and its end unchanged, and
    `run-rules-is-quiet`.
  - `valid-now-a-timer-waits-past-its-instant` (review focus 5):
    `%timer-due-p` is false for NOW equal to INSTANT and true one
    nanosecond later.
- [ ] **Step 2: run them and see them fail.** Expected: an unknown
  functor `claim-valid-now`.
- [ ] **Step 3: implement.**
- [ ] **Step 4: mutation check.** Drop the `:loss` entry: the
  production test hears no `:lost`. Make `%timer-due-p` `>=`: its
  test fails. Restore both.
- [ ] **Step 5: run the suite and `tests/check-build-warnings.sh`.**
  Expected: all pass (the suite's inventory test needs the class
  entry), no new warning.
- [ ] **Step 6: commit:**
  `rules: claim-valid-now/1, the reader's "holds now" (#509)`.

---

### Task 3: sequenced, and the body's two other readings

**Files:**
- Create: `rules/sequenced.lisp`, `tests/rules/sequenced-tests.lisp`
- Modify: `rules/compile.lisp` (the struct slot; `compile-rule`
  sets it), `rules/package.lisp` (two exports), `graph-db.asd`
  (`(:file "sequenced")` after `"standing"`;
  `(:file "sequenced-tests")` after `"valid-now-tests"`)

**Interfaces:**
- Produces:
  - `compiled-rule-unsequenced-reason` (slot, a string or NIL) and
    `(compiled-rule-sequenced-p compiled) => boolean`, both
    exported. `compile-rule` sets the slot from
    `(%sequenced-problem compiled)`.
  - `(%sequenced-problem compiled) => string or NIL`, the first of
    these that applies, in this order and these words:
    1. a production: `"a production"`;
    2. `"the head family is not temporal"`;
    3. `"the extent policy is stated"` (or `none`);
    4. `%compiled-recursive-p`: `"the rule is recursive"`;
    5. a top-level goal, labelled with `%goal-label`:
       - a claim read whose `?c` is not a named variable or whose
         family is not a literal:
         `"<goal> does not name its claim or its family"`;
       - `claim-valid-now/1`: `"<goal> reads the present"`;
       - `not` over a claim read: `"<goal> is a not over a claim"`;
       - any goal whose class in `*standing-query-functor-classes*`
         is not `:premise`, `:filter`, `:reader`, `:producer`,
         `:mutable-reader`, `:test` or `:clock`, and any `not`
         whose inner goal's class is not `:filter`, `:reader`,
         `:mutable-reader` or `:test`:
         `"<goal> is not a claim goal, a test or a threshold"`.
  - `(%sequenced-rule-p compiled) => boolean`:
    `compiled-rule-sequenced-p` and not `*merging-suspended*`.
  - `(%all-time-goals compiled) => goals`: for a
    `%sequenced-rule-p` rule, its goals less each `:loss`
    threshold's comparison goal, and less the `now/1` goal when no
    `:gain` threshold remains; for any other rule its goals, `eq`.
  - `(%as-of-goals compiled instant &optional (goals
    (compiled-rule-goals compiled))) => goals`: GOALS with
    `(graph-db::claim-valid-at ?c "<instant>")` directly after each
    top-level `claim/7` or `claim-absent/7` goal whose family is
    temporal, `?c` that goal's claim variable, the instant a
    timestamp rendered by `graph-db::%instant-string`. Nothing else
    moves, so a goal followed at once by `(claim-current ?c)` fuses
    to `claim-current-valid/10`.
  - Test helper `(seq-at (instant) &body body)`: BODY with
    `graph-db::*evaluation-instant*` bound to INSTANT.

- [ ] **Step 1: write the failing tests**, on compiled rules only.
  - `seq-the-up-rule-is-sequenced`: `union-rule`'s rule compiles
    sequenced, reason NIL.
  - `seq-reasons-name-what-keeps-a-rule-out`: one rule per line of
    `%sequenced-problem` above (a production; head family
    `rt-claim`;
    `:extent-policy :stated`; `tt-step` of
    `tests/rules/fixpoint-tests.lisp`; a `not` over a claim; a
    `findall`; `claim-valid-now`), each reason containing the
    quoted words.
  - `seq-all-time-goals-drop-a-loss-comparison`: `*fresh-body*`
    under an `rtt-claim` head: no `now` and no `instant<` goal
    left, every other goal kept in order. A body with one gain and
    one loss keeps `now` and the gain. A rule that is not sequenced
    answers its goals `eq`.
  - `seq-as-of-goals-restrict-the-temporal-claim-goals`:
    `*host-version-body*`'s two `rtt-claim` goals each gain one
    `claim-valid-at` directly after, on their own `?c`, with
    `"2026-06-01T00:00:00.000000000Z"`; an `rt-claim` goal gains
    none; and `graph-db::%fuse-validity` of the up rule's as-of
    goals begins with a `CLAIM-CURRENT-VALID` goal.
- [ ] **Step 2: run them and see them fail.** Expected: undefined
  function `compiled-rule-sequenced-p`.
- [ ] **Step 3: implement.** `rules/sequenced.lisp` comes last in
  the system because it reads `%functor-class`.
- [ ] **Step 4: run the suite and `tests/check-build-warnings.sh`.**
  Expected: all pass, no new warning.
- [ ] **Step 5: commit:**
  `rules: compile-rule says whether a rule is sequenced (#509)`.

---

### Task 4: the present pass and the history pass

**Files:**
- Modify: `rules/run.lisp` (`run-rule`, `run-rules`,
  `%run-compiled-rule`, `%reconcile-tuple-set`, `%reconcile-claims`,
  `%reconcile-provenance`; new `*history-pass*`, `%derive-tuples`,
  `%write-tuples`, `%held-now-tuples`, `%run-present-pass`),
  `rules/forward.lisp` (`enable-forward-rules`)
- Modify: `tests/rules/sequenced-tests.lisp`,
  `tests/rules/forward-tests.lisp`
  (`a-loss-threshold-retracts-at-its-flip-instant` only), and the
  `:history t` edits the global constraints allow

**Interfaces:**
- Consumes: Task 3's four functions; `claim-valid-now/1` in tests.
- Produces:
  - `run-rule (graph rule &key scope history)`,
    `run-rules (graph &key scope history)`,
    `enable-forward-rules (graph &key drain on-queue on-failure
    history)`; `*history-pass*`, true while a `:history t` pass
    runs.
  - `(%derive-tuples graph compiled report tuples)
    => (values desired order)`: each base tuple re-derived with its
    head bound over `(%all-time-goals compiled)`, merged; reads
    under the ambient `*claim-scope*`; adds to REPORT's inference
    and disjoint counts.
  - `(%write-tuples graph compiled report tuples desired order)
    => standing`: inside the caller's transaction, the sweep set
    and the two reconciles `%reconcile-tuple-set` does today.
  - `%reconcile-tuple-set` keeps its signature and is those two
    under `*claim-scope*` `(list graph)`.
  - `(%held-now-tuples graph compiled instant report)
    => list of (tuple . rule-version)`: the base tuples of the
    producer's current claims whose validity contains INSTANT.
    When the head's subject namespace is a literal, by the goals
    `(claim ?c FAMILY "ns" ?k "rel" ?ons ?ok) (claim-current ?c)
    (claim-valid-at ?c "<instant>") (claim-producer ?c "rule/NAME")`
    through `%solutions`; otherwise `claims-by-producer`, filtered
    the same way in Lisp. Tuples and versions are read inside the
    snapshot.
  - `(%run-present-pass graph compiled report scope) => report`,
    the plain pass of a `%sequenced-rule-p` rule (spec §4, §8.2):
    1. *selection*, under `%under-snapshots` of SCOPE and opening
       no transaction: the base tuples `%desired` names over
       `(%as-of-goals compiled *evaluation-instant*)`, and
       `%held-now-tuples`. Inside a caller's transaction it reads
       through that transaction and takes no snapshot, as the
       single-store path does today;
    2. the tuples to reconcile: those on one side only, and those
       on both whose held version is not the rule's (call 1);
    3. *write*: single-store, one transaction around
       `%reconcile-tuple-set`; with a foreign store in SCOPE,
       `%derive-tuples` under the scope's snapshots and then
       `%write-tuples` in a transaction;
    4. the report: `derived` and `swept` from the reconciles,
       `kept` per call 9, `inferences` the selection's plus the
       reconciles'.
    Refusals are reported by the handlers that branch of
    `%run-compiled-rule` already has; the write thunk resets the
    counts and `%reset-changes`, as `%derive` does.
  - `%run-compiled-rule`'s non-recursive branch: a sequenced rule
    takes `%run-present-pass`, or with HISTORY today's path over
    `(%all-time-goals compiled)`. A `:stated` rule without HISTORY
    takes today's path with `:spare-ended-before` the evaluation
    instant. Everything else is unchanged; a recursive stratum
    accepts HISTORY and ignores it.
  - `%reconcile-claims` gains `:spare-ended-before instant`: a
    current claim not re-derived whose validity ended before
    INSTANT is neither swept nor counted, and is returned as a
    third value SPARED. `%reconcile-provenance` gains `:spared`:
    the records of those claims are left as they are.

- [ ] **Step 1: write the failing tests**, with `union-deploy`,
  `union-rule` and `union-live`, no forward mode unless said.
  - `seq-a-plain-pass-derives-what-holds-now`: web on h1 over
    [Feb 1, Apr 30], api on h2 from Mar 1, open (2026). At Jun 1:
    derived 1, the claim api from Mar 1 with an unknown end; web
    has no claim.
  - `seq-a-history-pass-derives-the-past`: the same store with
    `:history t`: two current claims, web's exactly [Feb 1,
    Apr 30].
  - `seq-a-plain-pass-leaves-closed-runs-alone`: after that, a
    plain pass at Jun 1 derives 0 and sweeps 0, and web's claim is
    current.
  - `seq-a-premise-that-closes-closes-its-conclusion` (spec §15):
    api open from Mar 1; plain pass at Jun 1; the premise closed at
    Jul 31 (`close-validity`); plain pass at Sep 1: the same node,
    current, ending Jul 31; derived 0, swept 0.
  - `seq-a-retracted-premise-retracts-its-conclusion`: instead of
    closing, the premise is retracted: plain pass at Sep 1 sweeps
    1 and no current claim is left.
  - `seq-derived-ended-and-derived-again-is-two-claims` (spec
    §15): web on h1 over [Feb 1, Feb 28], plain pass at Feb 15;
    then web on h2 from Apr 1, open, plain pass at Apr 15: two
    current claims, [Feb 1, Feb 28] and one from Apr 1.
  - `seq-a-past-change-waits-for-a-history-pass` (spec §15): web
    over [Feb 1, Apr 30] derived by `:history t`; a second
    deployment over [Apr 15, May 31] is written; a plain pass at
    Sep 1 leaves the claim ending Apr 30; `:history t` moves its
    end to May 31.
  - `seq-a-new-version-rebuilds-what-holds-now` (call 1): the two
    claims of the history test at version "1"; the rule saved as
    version "2"; a plain pass at Jun 1 leaves api's claim at "2"
    and web's at "1"; `:history t` brings web's to "2".
  - `seq-the-selection-reads-the-present` (spec §15): three apps
    deployed from 2026-01-01, open, and 20 other apps whose one
    deployment ended in 2025; `:history t`, then a plain pass at
    2026-12-01 under `counting-resolutions`: the count is above 0.
    Add 200 more apps that ended in 2025 and `:history t` again:
    the next plain pass's resolution count and
    `rule-report-inferences` both equal the first's.
  - `seq-a-plain-pass-inside-a-transaction` (review focus 1): the
    first test's `run-rule` called inside
    `with-transaction`: the same single claim.
  - `seq-a-foreign-premise-reaches-the-reconcile` (review focus 2):
    with `with-two-stores`, the rule in A, `:scope (list a b)`, one
    open deployment and one that ended, both written in B: the
    plain pass derives the open one and `:history t` both.
  - `seq-an-open-only-filter-loses-the-history` (review focus 3):
    the up body plus `(claim-valid-to ?p nil)`: sequenced; derived
    while the premise is open; after the premise closes, a plain
    pass retracts the claim.
  - `seq-a-stated-rule-keeps-its-ended-runs` (call 8): a `:stated`
    rule "recent", period `?start` to `?until` thirty days later,
    whose body also says `(now ?t) (instant< ?t ?until)`; web on
    h1 from Feb 1. A plain pass at Feb 10 derives [Feb 1, Mar 3].
    A plain pass at Jun 1 sweeps 0, and the claim and its
    `derived-from` record are current. `:history t` at Jun 1
    sweeps 1.
  - In `forward-tests.lisp`, rewrite
    `a-loss-threshold-retracts-at-its-flip-instant` as
    `a-loss-threshold-ends-its-claim-and-keeps-it-current` (spec
    §15): after the flip instant has passed, the same node is
    current, its end is the flip instant, `(claim-valid-now ?c)`
    answers no row for it where `(claim-current ?c)` answers one,
    and `run-rules-is-quiet`.
- [ ] **Step 2: run them and see them fail.** Expected: an unknown
  keyword `:history`; the first test derives 2.
- [ ] **Step 3: implement.**
- [ ] **Step 4: mutation check.** Leave `claim-valid-at` out of
  `%as-of-goals`: the selection test's counts grow. Reconcile no
  held-only tuple: the closing test keeps an open end. Use the
  goals as written in `%derive-tuples`: the loss test finds the
  claim retracted. Drop `:spared` from the provenance call: the
  stated test loses its record. Restore each.
- [ ] **Step 5: run the suite and `tests/check-build-warnings.sh`.**
  Apply the one allowed edit where it is needed and list each test
  edited. Expected: all pass, no new warning.
- [ ] **Step 6: commit:**
  `rules: a full pass reads the present; :history rebuilds the past (#509)`.

---

### Task 5: the forward step reaches the past, and the timers

**Files:**
- Modify: `rules/run.lisp` (`%run-stratum`'s `goal-lists`),
  `rules/thresholds.lisp` (`%schedule-rule`)
- Modify: `tests/rules/sequenced-tests.lisp`

**Interfaces:**
- Consumes: `%all-time-goals`, `%as-of-goals`, `%sequenced-rule-p`,
  `*history-pass*`.
- Produces:
  - On a forward delta a sequenced rule's variants are
    `(%variants c :all-goals t :goals (%all-time-goals c))`.
  - `%schedule-rule`, for a `%sequenced-rule-p` rule: `:loss`
    thresholds are never scheduled; with no delta and no
    `*history-pass*` the threshold-less body is read through
    `%as-of-goals` at the evaluation instant (call 3). Other rules
    schedule as today.

- [ ] **Step 1: write the failing tests**, under
  `enable-forward-rules`.
  - `seq-forward-a-premise-already-past-its-flip` (review focus
    4): a rule "young", head `(claim ?c rtt-claim "app" ?a "young"
    nil nil)`, body the deployed-on goal, `(claim-current ?p)`,
    `(claim-valid-from ?p ?s) (instant-offset ?s "P30D" ?d)
    (now ?t) (instant< ?t ?d)`. A deployment from 2026-02-01 is
    committed: one current claim over [Feb 1, Mar 3], and
    `run-rules-is-quiet`.
  - `seq-forward-a-past-change-is-reconciled` (spec §15): the up
    rule; web over [Feb 1, Apr 30] committed, then a deployment
    over [Apr 15, May 31]: the one current claim ends May 31.
    Expected to pass before this task's code; it is the pin.
  - `seq-loss-timers-are-not-scheduled` (call 4): the rule "fresh"
    of `forward-tests.lisp`, one commit: `:timers` 0. The same
    body under an `rt-claim` head: `:timers` 1.
  - `seq-a-plain-pass-schedules-from-the-present` (call 3): the
    rule "settled" over temporal premises with a three-second
    gain, one open premise and one that ended in 2025, both
    written before the opt-in: `enable-forward-rules` leaves
    `:timers` 1; with `:history t`, 2.
- [ ] **Step 2: run them and see them fail.** Expected: no "young"
  claim; `:timers` 1 where 0 is wanted, 2 where 1.
- [ ] **Step 3: implement.**
- [ ] **Step 4: mutation check.** Build the variants from the goals
  as written: the first test fails. Schedule `:loss` again: the
  timer test fails. Read the scheduler's body as written on a plain
  pass: the last test counts 2. Restore each.
- [ ] **Step 5: run the suite and `tests/check-build-warnings.sh`.**
  Expected: all pass, no new warning.
- [ ] **Step 6: commit:**
  `rules: delta variants read over all time; loss timers go (#509)`.

---

### Task 6: the after cases, and the documents

**Files:**
- Modify: `docs/perf-baselines.md`, `docs/rules.md`,
  `CHANGELOG.md`, `docs/vivace-graph-v3-doc.org` (the rules
  chapter), `docs/codebase-notes.md` where it names a changed
  function, `docs/architecture.md` where a figure names a changed
  path, the spec's §10, and a dated pointer in
  `docs/superpowers/specs/2026-11-04-forward-rules-design.md` §5.2

- [ ] **Step 1: the after rows** of Task 1's two benches on `linux-xen-1`, in
  the same entry, beside the before rows.
- [ ] **Step 2 (session): the measured store's after rows**, on a
  fresh copy, the same steps as Task 1's plus the join's plain
  pass and `:history t`. Into spec §10 with the before rows, and
  the sentence that decides the keyed validity read: file it if
  the join's plain pass is still dominated by a later goal reading
  its key's history, and say so on #509 either way.
- [ ] **Step 3: documents.** `docs/rules.md`: "Validity of a
  derived claim" gains believed against holding, the sequenced
  rule and `compiled-rule-unsequenced-reason`, the three readings,
  what a plain pass does not see (spec §4.1 and calls 2 and 3),
  `:history t`, the open-only filter, and `:stated` with a `now`
  test (call 8); the threshold section says a loss bounds and no
  longer retracts in a sequenced rule; the functor table gains
  `claim-valid-now/1`; the lost-derivations table is checked
  against the code. Spec §11's one consumer change is stated in
  the changelog in its own words: a reader that used
  `claim-current` to mean "holds now" says `claim-valid-now`. The
  manual in its voice. The forward-rules design: one dated line at
  §5.2 pointing at spec §8.
- [ ] **Step 4: commit:**
  `rules: ended periods documented, and their cost (#509)`.
- [ ] **Step 5: hand back.** The branch and its commits; the
  suite's check count before and after; every existing test edited
  and how; the bench rows; the measured store's rows; and anything
  under "Calls this plan makes" or "Review focus" that behaved
  otherwise than written.

---

## After the build (2026-12-01)

Where the branch departs from the plan above:

- **`%as-of-goals` moves one goal** (Task 3 says nothing moves). A
  later top-level `(claim-current ?c)` is brought up behind its claim
  goal, so the three fuse to the validity route. The measured store's
  join has two comparisons between them, and without the move its
  plain pass read the first relation's whole history (9.4 s against
  0.4 s; spec §10.1).
- **The `:stated` spare applies in any family** (Task 4 gated it on a
  temporal head). The spec's §8.6 names every `:stated` rule; a
  reviewer worker caught the gate.
- **`%held-now-tuples` answers a hash table,** not a list, so the
  present pass does not look a tuple up in time proportional to the
  present.
- **One test asserts an envelope, not exact bounds:** a loss threshold
  over a premise with an exact start gives a ranged start, which
  predates this unit (#514).
- **A keyed validity read is not filed** (Task 6, step 2): spec
  §10.1.

Existing tests given `:history t` and nothing else, fourteen: in
`union-tests.lisp`, `union-overlapping-derivations-are-one-run`,
`union-a-gap-makes-two-runs`, `union-abutting-derivations-are-one-run`,
`union-two-nanoseconds-apart-are-two-runs`,
`union-does-not-depend-on-order`, `union-a-second-run-is-quiet` and
`union-a-rerun-follows-the-facts`; in `run-tests.lisp`,
`validity-is-the-intersection-of-the-premises`,
`a-refused-derivation-leaves-the-previous-one-intact`,
`a-temporal-rerun-keeps-its-claims` and
`a-kept-claims-extent-follows-its-premises`; in `forward-tests.lisp`,
`claim-by-dedupe-key-matches-a-temporal-claim-by-its-extent-start`;
in `scope-tests.lisp`,
`cross-store-validity-intersects-across-stores`; in
`stated-period-tests.lisp`, `stated-older-rule-records-run-unchanged`.
Rewritten: `a-loss-threshold-retracts-at-its-flip-instant`, now
`a-loss-threshold-ends-its-claim-and-keeps-it-current`.

The rules suite: 1,613 checks before the unit, 1,747 after, all
passing on SBCL 2.6.6; `tests/check-build-warnings.sh` reports none.
Nine mutations each failed a test. The spacetime suite, ECL and CCL
were not run.
