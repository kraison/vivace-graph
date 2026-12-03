# `not` over a claim (#509, unit 4): implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use
> superpowers:subagent-driven-development (recommended) or
> superpowers:executing-plans to implement this plan task-by-task.
> Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** a sequenced rule may say `not` over a claim: its conclusion
holds where its premises hold and no blocker does, as runs, and a
blocker's change is reconciled by the forward step without a full
pass.

**Architecture:** `cl-temporal-extent` gains `extent-difference`.
`compile-rule` records each top-level `not` over one claim goal as a
**blocker**, and such a rule is sequenced. The over-all-time reading
replaces each such `not` by a goal that collects every claim the
negated goal matches; `%desired` cuts their periods out of the
solution's, and the pieces merge into runs as any solutions do. The
as-of reading restricts the negated claim to the instant, so negation
in a plain pass is ordinary. A commit that touches a negated relation
selects base tuples through a variant with the negated claim goal
made positive, and each gets a tuple reconcile.

**Tech stack:** Common Lisp (SBCL to verify), FiveAM,
`cl-temporal-extent` 0.5.0.

**Spec:** `docs/superpowers/specs/2026-12-01-derived-claim-validity-design.md`,
§9 and the U4 lines of §15; §4 and §8 for what it builds on. This is
the last unit of #509.

## Global constraints

- **Two repositories.** Task 1 is in `~/work/cl-temporal-extent`
  (public, default branch `master`; issue #9 there), on branch
  `feat/extent-difference` in a worktree at
  `~/work/worktrees/cte-extent-difference`. Tasks 2 to 5 are here on
  branch `not-over-claim-509`, cut from `ended-periods-509` (unit 3,
  unmerged when this was written), in
  `.worktrees/not-over-claim-509`. If unit 3 changes in review, this
  branch is rebased on it.
- **The engine's tests read the library's unmerged branch** through a
  private registry, so nothing waits on a merge:
  `XDG_CONFIG_HOME=$HOME/.cache/vg-not-509/config`, holding
  `common-lisp/source-registry.conf.d/10-cte.conf` with one
  `(:directory ...)` entry for the library worktree, and
  `XDG_CACHE_HOME=$HOME/.cache/vg-not-509`. Check once that
  `(asdf:system-source-directory :cl-temporal-extent)` answers the
  worktree. CI clones the library's `master`, so the library is
  merged and pushed before this branch is pushed; both are Kevin's
  to say, asked for at the hand back. After the merge the suite is
  run once without `XDG_CONFIG_HOME`.
- One commit per task. No push and no merge without Kevin's word.
- Lisp: spaces only, 80 columns hard, terse comments that point at
  the spec section.
- Tests: one with `tests/rules/run-test.sh TEST-NAME`, the suite
  with `tests/rules/run-test.sh RULES-SUITE`, both under the two
  variables above. Never the full repository suite by hand.
- **No test may depend on today's date.** A full pass binds the
  evaluation instant with `seq-at`; a forward test uses periods in
  2026 or open ones, or short offsets from the real clock as the
  threshold tests do.
- New names in `tests/rules/` start `blk-`; `rg` finds no earlier
  use of a new name. Local variables are named plainly.
- **Scope.** Only a rule that `compile-rule` calls sequenced and
  that holds a blocker changes. Every other rule, a `not` over a
  claim included, behaves exactly as before.
- **Existing tests.** Two edits are allowed: in
  `tests/rules/sequenced-tests.lisp`, the `not` case of
  `seq-reasons-name-what-keeps-a-rule-out` and its body
  `*seq-not-claim-body*` (Task 3); in `tests/rules/union-tests.lisp`,
  the docstring of `union-forward-a-full-pass-tells-the-later-stratum`
  (Task 4), whose assertions must pass unchanged. Any other failing
  test is reported, not edited.
- Public repositories: nothing about who consumes the engine. The
  measured store is "a copy of a 940,000-claim store"; its scripts
  live outside this repository.
- **Who runs what.** Task 1 and the bench and documents of Tasks 2
  and 5 are well specified and go to workers. Tasks 3 and 4 are
  written in the session and read by a reviewer worker, as unit
  3's were. The measured-store steps are the session's.

## Calls this plan makes

The spec leaves these open or says otherwise; each is Claude's and
stands until Kevin corrects it.

1. **One claim goal per `not`.** A blocker is `(not C)` or
   `(not (if C T))`: C a claim goal that names its claim, T a test
   of it, or a nested `if` of tests. The spec speaks of "the
   intersection of its claims' extents"; a `not` over a join of
   claims is left unsequenced, with a reason, until something asks
   for it.
2. **Every claim the negated goal matches is a blocker.**
   `(if C T)` commits to C's first solution (#515), so the body as
   written tests one claim. A sequenced rule reads the form as "each
   C that passes T", which is what `docs/rules.md` tells an author
   it means.
3. **A blocker is cut out by its outer envelope,** the earliest of
   its start to the latest of its end, with one nanosecond clear on
   each side: the readers' "possibly valid" and the stores' own
   convention for abutting periods (spec §7.1).
4. **A solution with no extent is dropped by any blocker,** as `not`
   drops it today.
5. **A blocker is not provenance.** No `derived-from` record names
   it and `premises-of` does not list it. Its changes reach the
   tuple through the selecting variant, not through `dependents-of`.
6. **The scheduler reads a sequenced rule's body without its
   blockers.** A blocker may end before a gain's flip instant; a
   timer that finds its tuple blocked changes nothing, and a timer
   never scheduled is a conclusion that never starts.
7. **A plain pass sees only a blocker that covers the evaluation
   instant.** One written for a period already over, or one still to
   come, leaves "holds now" as it was (spec §4.1, and unit 3's call
   2, applied to blockers). Forward mode and `:history t` see both.
8. **A stratum where a touched `not` belongs to a rule that is not
   sequenced takes the full path for all its rules,** as today. A
   sequenced rule sharing that stratum then misses a past blocker
   until a history pass. Two rules of one head relation, one of them
   unsequenced, is the only way to get there.
9. **A wholly blocked solution is not counted** under
   `disjoint-premises` or anywhere else: before this unit it was not
   a solution.
10. **`extent-difference` takes `:gap-nsec`, default 0,** as
    `extent-union` does; the engine passes 1.
11. **In the as-of reading a blocker with no extent blocks,** in any
    family: the restriction is "valid at the instant, or has no
    extent". Restricting only by validity would let a plain pass
    never derive what such a blocker's absence allows.

## Review focus

Inputs the spec implies and no acceptance line names, most likely
first. Each has its test in the task named.

1. Blockers that overlap each other, and a blocker that overlaps a
   run's edge instead of its middle: the pieces are right and no
   instant is both concluded and blocked. Task 3.
2. A retracted blocker under a `not` that does not test
   `claim-current`: it still blocks (#479). Task 3.
3. A gain threshold whose solution is blocked when its premise
   arrives, the blocker ending before the flip: the conclusion still
   starts at the flip, with no commit to trigger it. Task 4.
4. A blocker in another store of a `:scope`: a full pass reads it.
   Task 3.
5. A blocker whose period is edited in place: the commit carries the
   old version and the new, and the gap moves. Task 4.

---

### Task 1: `extent-difference` in `cl-temporal-extent`

**Files** (in `~/work/worktrees/cte-extent-difference`):
- Modify: `src/allen.lisp`, `src/package.lisp`,
  `cl-temporal-extent.asd` (version `0.5.0`), `CHANGELOG.md`,
  `README.md`
- Test: `tests/allen-tests.lisp`, `tests/property-tests.lisp`

**Interfaces:**
- Produces:
  `(extent-difference a b &key (gap-nsec 0) precision semantics
  standing) => list of extents`, exported: the parts of A that B
  does not cover, zero, one or two, in time order.
  - A and B certainly disjoint (`extents-disjoint-p`): A alone, with
    the keywords applied.
  - Otherwise B's **envelope** is cut out, on the effective bounds:
    from the earliest of B's start to the latest of B's end.
    - A piece before B when A's earliest start is before B's
      earliest start: A's start bound as it is, and the exact end
      GAP-NSEC before B's earliest start.
    - A piece after B when A's latest end is after B's latest end,
      or A's end is unknown and B's is not: the exact start GAP-NSEC
      after B's latest end, and A's end bound as it is, an unknown
      end staying `(unknown-bound)`.
    - B's end unknown or unbounded: no piece after. B's start
      unbounded: no piece before. A piece whose end would fall
      before its start is left out.
  - A an instant: `(A)` when disjoint from B, else NIL. B an instant
    cuts its envelope like an interval.
  - A piece's bounds are normalised as `extent-intersection`'s are.
    PRECISION defaults to the coarser, SEMANTICS and STANDING to
    A's. `TYPE-ERROR` on a non-extent or a negative GAP-NSEC.

- [ ] **Step 1: write the failing tests.** In `allen-tests.lisp`,
  each its own test, exact bounds on 2026 dates unless said:
  - B in A's middle, A `[Jan 1, Jun 30]`, B `[Mar 1, Mar 31]`: at
    `:gap-nsec 1`, `[Jan 1, Mar 1 - 1 ns]` and
    `[Mar 31 + 1 ns, Jun 30]`; at the default, `[Jan 1, Mar 1]` and
    `[Mar 31, Jun 30]`;
  - B over A's start, and B over A's end: one piece each;
  - B covering A, and A itself: NIL;
  - disjoint: one extent with A's bounds;
  - A open, B closed in its middle: the second piece's end is
    `bound-unknown-p`;
  - B open: only the piece before; B's start unbounded: only the
    piece after;
  - B's start fuzzy (earliest Mar 1, latest Mar 10) and B's end
    fuzzy (earliest Mar 20, latest Mar 31): cut at Mar 1 and Mar 31;
  - A's start fuzzy, B in the middle: the first piece keeps A's
    start bound;
  - A starting at B's start: no piece before; A ending at B's end:
    no piece after;
  - A `[Jan 1, Jan 1 + 5 ns]`, B from `Jan 1 + 3 ns`, `:gap-nsec
    10`: NIL;
  - A an instant inside B: NIL; outside: `(A)`; B an instant in A's
    middle at `:gap-nsec 1`: two pieces;
  - a non-extent and a negative gap signal `type-error`; the keyword
    defaults.
  In `property-tests.lisp`, for random pairs with exact bounds at
  `:gap-nsec 1`: every piece is disjoint from B; every piece's
  intersection with A has the piece's bounds; the pieces and
  `(extent-intersection a b)`, sorted by start and folded through
  `extent-union :gap-nsec 1`, give A's bounds; `(extent-difference a
  a)` is NIL.
- [ ] **Step 2: run the library's suite and see them fail** (the
  README says how). Expected: undefined function
  `extent-difference`.
- [ ] **Step 3: implement** beside `extent-union`.
- [ ] **Step 4: run the suite.** Expected: all pass.
- [ ] **Step 5: document.** CHANGELOG under Unreleased; the README's
  function list; the `.asd` version.
- [ ] **Step 6: commit** on `feat/extent-difference`:
  `feat(allen): extent-difference, the parts of one extent another does not cover (#9)`.

---

### Task 2: the before cases

**Files:**
- Modify: `tests/perf/rules-bench.lisp`, `docs/perf-baselines.md`

**Interfaces:**
- Produces: `bench-blocked-full-pass` and `bench-blocked-forward-step`,
  run by `tests/perf/run-bench.sh`, recording `not-full-N`,
  `not-again-N` and `not-step-N` in milliseconds for N = 0, 1,000
  and 10,000.

- [ ] **Step 1: the bench**, on unit 3's store (`ps-seed`, family
  `pu-claim`; read its helpers first): 100 apps with one open
  deployment each, plus N apps whose deployment ended in 2021. The
  rule is `ps-make-up-rule`'s with
  `(not (claim ?m pu-claim "app" ?a "paused" nil nil))` added.
  `not-full-N`: `run-rule` from scratch. `not-again-N`: the same
  call again. `not-step-N`: with forward mode on, one commit that
  writes a `paused` claim for one open app over March 2020, and its
  step. Each the median of five, on a fresh store per figure.
- [ ] **Step 2: record the before rows** on `linux-xen-1` at this branch's
  base commit, in `docs/perf-baselines.md` in the form the unit 3
  entry there uses, saying the unit's code is not yet in.
- [ ] **Step 3 (session): the measured store's before rows**, on a
  fresh copy of the copy, at the base commit: a clock-threshold rule
  with a `not` over a claim, its head in the family with validity
  and no open-only filter: from scratch and again; the run
  `enable-forward-rules` makes; a blocker written for one derived
  tuple and its step; that blocker retracted and its step. The
  figures go to #509 and, with Task 5's, into spec §10.
- [ ] **Step 4: commit:**
  `rules bench: a full pass and a step for a rule with not (#509)`.

---

### Task 3: blockers, compiled, read and cut out

One task and one commit: a rule with a blocker must not be called
sequenced before its blockers are subtracted.

**Files:**
- Modify: `rules/compile.lisp` (the struct slot; `compile-rule` sets
  it), `rules/sequenced.lisp` (`%sequenced-goal-problem`,
  `%all-time-goals`, `%as-of-goals`; new `%blocker-parts`,
  `%blockers`, `%goals-without-blockers`, `%blocker-variants`),
  `rules/run.lisp` (`%desired`; new `%minus-blockers`),
  `graph-db.asd` (the library floor `"0.5.0"`;
  `(:file "blocker-tests")` after `"sequenced-tests"`),
  `tests/rules/sequenced-tests.lisp`
- Create: `tests/rules/blocker-tests.lisp`

**Interfaces:**
- Consumes: `temporal-extent:extent-difference` (Task 1).
- Produces:
  - `(%blocker-parts goal) => (values claim-goal tests)` or NIL: GOAL
    is a blocker when it is `(not C)` or `(not (if C T))`, C a
    `%claim-read-goal-p` goal whose claim is a named variable, T a
    goal whose class is in `+sequenced-negated-classes+` or an `if`
    of two such, at any depth. TESTS is T flattened, in order.
  - `compiled-rule-blockers` (slot): one entry per top-level blocker
    of the body, in body order,
    `(NOT-GOAL CLAIM-GOAL COLLECTOR VAR)`. NOT-GOAL is `eq` to its
    element of `compiled-rule-goals`. VAR is a fresh uninterned
    variable `?%BLOCKERS`, in neither `compiled-rule-vars` nor
    `compiled-rule-body-vars`. COLLECTOR is
    `(aggregate-all (bag ?b) INNER VAR)`, `?b` CLAIM-GOAL's claim
    variable, INNER the claim goal alone or
    `(and CLAIM-GOAL T1 ... Tn)`: `and`, never `if` (call 2), with
    the symbols the guard writes. `compile-rule` sets the slot from
    `(%blockers goals)`; a production's is NIL.
  - `%sequenced-goal-problem`: a blocker is no problem. Any other
    `not` with a claim read anywhere inside it answers
    `"<goal> does not name its claim"` when it has a blocker's shape
    but for the anonymous `?`, else
    `"<goal> is a not over more than one claim goal and its tests"`.
    The reason `"<goal> is a not over a claim"` is gone.
  - `%all-time-goals`, for a `%sequenced-rule-p` rule: as today, and
    each blocker's NOT-GOAL replaced in place by its COLLECTOR.
  - `(%goals-without-blockers compiled goals) => goals`: GOALS less
    every blocker's NOT-GOAL and COLLECTOR, by `eq`.
  - `(%blocker-variants compiled) => list of goal lists`: for a
    `%sequenced-rule-p` rule, one per blocker:
    `(rule-delta ?b "REL")`, the CLAIM-GOAL, then
    `(%goals-without-blockers compiled (%all-time-goals compiled))`
    in order; NIL for any other rule. Task 4 is its caller.
  - `%as-of-goals`: as today, and each blocker's NOT-GOAL in GOALS
    replaced in place by
    `(not (and CLAIM-GOAL COVER T1 ... Tn))`, COVER being
    `(or (claim-valid-at ?b "<instant>")
    (not (claim-valid-from ?b ?any)))` with `?any` a fresh
    uninterned variable (call 11).
  - `(%minus-blockers extent blockers) => list of extents`: EXTENT
    less each of BLOCKERS, claim nodes, in turn, by
    `extent-difference` with `:gap-nsec 1 :semantics :validity
    :standing :inferred`. A blocker with no extent leaves NIL. A NIL
    EXTENT answers `(nil)` with no blockers and NIL with any (call
    4).
  - `%desired`: the blockers **active** in GOALS are the entries
    whose COLLECTOR is a goal of GOALS by `eq`. Their VARs are
    appended to the variables `%solutions` selects. A solution that
    is not disjoint gives one entry per piece of
    `(%minus-blockers extent claims)`, CLAIMS the nodes its active
    VARs hold, each with the solution's premises; no piece, no entry
    and no count (call 9). The blockers' extents are read inside the
    evaluation, as the premises' are. With no active blocker
    `%desired` does what it does today.
  - Nothing else changes: the history pass, the tuple reconcile and
    the present pass already read through `%all-time-goals` and
    `%as-of-goals`. Until Task 4 a change under a blocker still
    takes the forward step's full path, which is the present pass.
  - Test helpers: `*blk-body*`, `*union-body*` plus
    `(not (claim ?m rtt-claim "app" ?a "paused" nil nil))`;
    `*blk-current-body*`, the same with
    `(not (if (claim ?m rtt-claim "app" ?a "paused" nil nil)
    (claim-current ?m)))`; `*blk-rt-body*` and
    `*blk-rt-current-body*`, those two with the negated goal over
    `rt-claim`; `(blk-pause g app from &optional to) => claim`, a
    unary `paused` claim of `rtt-claim` for APP, producer `"ops"`;
    `(blk-pause-timeless g app) => claim`, the same in `rt-claim`
    with no extent; `(blk-rule g &rest args)`, `union-rule` with
    `:body *blk-body*` unless ARGS say otherwise;
    `(blk-rows g compiled goals) => rows`, `%solutions` over GOALS
    with each blocker's VAR appended to the rule's vars.

- [ ] **Step 1: write the failing tests of the readings**, on
  compiled rules and `%solutions` only. Fixture: `union-deploy`.
  - `blk-a-not-over-a-claim-is-sequenced`: `*blk-body*` and
    `*blk-current-body*` under the up head compile sequenced, with
    one blocker each; the entry's NOT-GOAL is a member of the goals
    by `eq`; the second's INNER starts with `AND` and holds the
    claim goal and a `CLAIM-CURRENT` goal.
  - `blk-reasons-name-a-not-that-is-no-blocker`: the negated claim
    written with `?` answers a reason containing
    `does not name its claim`; `(not (if (claim ?m rtt-claim "app"
    ?a "paused" nil nil) (claim ?n rtt-claim "app" ?a "frozen" nil
    nil)))` one containing `more than one claim goal`.
  - `blk-all-time-goals-collect-every-blocker`: no `NOT` goal is
    left and the collector stands where the `not` stood. Web
    deployed from 2026-02-01, paused over March and over May; api
    deployed, never paused: `blk-rows` gives web two claims and api
    NIL. With `*blk-current-body*` and the March pause retracted,
    web's list is the May pause alone; the same with May retracted
    and March left (call 2: the answer does not depend on which
    claim the index returns first).
  - `blk-as-of-goals-restrict-the-blocker`: web deployed from
    2026-02-01, paused over March: the as-of goals at 2026-03-15
    answer no row for web, at 2026-04-15 one. Under `*blk-rt-body*`
    with `blk-pause-timeless`, no row at either instant.
  - `blk-variants-make-the-blocker-positive`: one variant; its first
    goal is `RULE-DELTA` on the blocker's claim variable and
    `"paused"`, its second the claim goal by `eq`, and no `NOT` and
    no `AGGREGATE-ALL` goal follows. A rule with an `rt-claim` head
    answers NIL.
  - In `sequenced-tests.lisp`: `*seq-not-claim-body*` becomes the
    join above and its case expects `more than one claim goal`.
- [ ] **Step 2: write the failing tests of the passes**, with
  `seq-at` and `run-rule`, no forward mode. Web is on h1 from
  2026-02-01, open, and the pass is `:history t` at 2026-06-01,
  unless said.
  - `blk-a-blocker-in-the-middle-makes-two-runs`: paused over
    `[Mar 1, Mar 31]`: derived 2, exactly `[Feb 1, Mar 1 - 1 ns]`
    and one from `Mar 31 + 1 ns`, open. `premises-of` each is the
    deployment alone (call 5).
  - `blk-blockers-that-overlap-cut-once` (review focus 1): pauses
    `[Mar 1, Apr 15]` and `[Apr 1, Apr 30]`: runs
    `[Feb 1, Mar 1 - 1 ns]` and from `Apr 30 + 1 ns`.
  - `blk-a-blocker-over-an-edge-shortens-the-run` (review focus 1):
    web over `[Feb 1, Apr 30]`, pauses `[Jan 1, Feb 10]` and
    `[Apr 20, May 31]`: one run,
    `[Feb 10 + 1 ns, Apr 20 - 1 ns]`.
  - `blk-a-blocker-with-no-extent-blocks-all-time` (spec §15):
    `*blk-rt-body*` and `blk-pause-timeless`: `:history t` and a
    plain pass each derive 0.
  - `blk-a-retracted-blocker-blocks-a-plain-not` (review focus 2):
    the March pause retracted. Under `*blk-body*` there are still
    the two runs; under `*blk-current-body*` one run from Feb 1.
  - `blk-a-plain-pass-reads-the-blocker-of-now`: paused over
    `[May 15, Jun 15]`. A plain pass at Jun 1 derives 0. One at
    Jul 1 derives 2: `[Feb 1, May 15 - 1 ns]` and from
    `Jun 15 + 1 ns`.
  - `blk-a-plain-pass-misses-a-past-blocker` (call 7): a plain pass
    at Jun 1 derives the run from Feb 1; the March pause is then
    written; a plain pass at Jun 1 derives 0 and sweeps 0;
    `:history t` leaves the two runs.
  - `blk-a-blocker-in-another-store` (review focus 4):
    `with-two-stores`, the rule and the deployment in A, the March
    pause in B, `:scope (list a b)`: the two runs.
  - `blk-a-wholly-blocked-solution-is-not-counted` (call 9): web
    over `[Feb 1, Apr 30]`, paused over `[Jan 1, Dec 31]`: derived 0
    and `rule-report-disjoint-premises` 0.
- [ ] **Step 3: run them and see them fail.** Expected: undefined
  function `compiled-rule-blockers`.
- [ ] **Step 4: implement.**
- [ ] **Step 5: mutation check.** Build INNER with `if`: the
  retracted-pause reading test loses a blocker in one of its two
  orders. Leave COVER's second arm out: the timeless as-of test
  answers a row. Skip `%minus-blockers`: the middle test finds one
  run. Pass `:gap-nsec 0`: its bounds fail. Treat a blocker with no
  extent as none: the timeless pass derives 1. Restore each.
- [ ] **Step 6: run the suite and `tests/check-build-warnings.sh`.**
  Expected: all pass, no new warning.
- [ ] **Step 7: commit:**
  `rules: a not over one claim cuts its period out of the conclusion (#509)`.

---

### Task 4: a change under a `not` selects tuples

**Files:**
- Modify: `rules/run.lisp` (`%delta-touch`, `run-forward-strata`,
  `%run-stratum`; new `%blocker-delta`), `rules/thresholds.lisp`
  (`%schedule-rule`), `tests/rules/blocker-tests.lisp`,
  `tests/rules/union-tests.lisp` (one docstring)

**Interfaces:**
- Consumes: `%blocker-variants`, `%goals-without-blockers`,
  `compiled-rule-sequenced-p`.
- Produces:
  - `%delta-touch`: a touch on a `not` of a sequenced rule, in a
    stratum with no recursive rule, counts as a positive touch does
    (`:forward`). On any other rule it is `:full`, as today (call
    8).
  - `(%blocker-delta delta stratum) => table`: relation -> claims,
    DELTA's claims of **either** weight under the negative reads of
    STRATUM's sequenced rules; empty when STRATUM has a recursive
    rule.
  - `%run-stratum (graph stratum scope &key forward-delta
    blocker-delta)`: in round 0 of a forward run each sequenced rule
    also evaluates its `%blocker-variants` with `*rule-delta*` bound
    to BLOCKER-DELTA. Their solutions only name base tuples, which
    join that round's tuple reconcile with the ones the positive
    variants named.
  - `run-forward-strata`: the `:forward` branch passes
    `(%blocker-delta pending stratum)` and calls `%run-stratum` when
    either table has an entry. The reports' path is `:forward`.
  - `%schedule-rule`: for a sequenced rule, the body it reads goes
    through `%goals-without-blockers` first (call 6).

- [ ] **Step 1: write the failing tests**, under
  `enable-forward-rules`. Web is on h1 from 2026-02-01, open, unless
  said; each ends with `run-rules-is-quiet`.
  - `blk-forward-a-blocker-splits-and-its-retraction-rejoins` (spec
    §15): `*blk-current-body*`. One current claim. The March pause
    is committed: two current claims, `[Feb 1, Mar 1 - 1 ns]` and
    from `Mar 31 + 1 ns`, and no report of
    `forward-state-last-reports` has path `:full`. The pause is
    retracted: one current claim, from Feb 1, open.
  - `blk-forward-a-past-blocker-splits-a-closed-run` (spec §15):
    web over `[Feb 1, Apr 30]`, then the March pause: two current
    claims, the second `[Mar 31 + 1 ns, Apr 30]`.
  - `blk-forward-a-timeless-blocker-retracts` (spec §15):
    `*blk-rt-current-body*`; `blk-pause-timeless` leaves no current
    claim; its retraction brings back the run from Feb 1.
  - `blk-forward-an-edited-blocker-moves-the-gap` (review focus 5):
    the March pause, then its extent saved in place as
    `[Apr 1, Apr 30]`: current claims `[Feb 1, Apr 1 - 1 ns]` and
    from `Apr 30 + 1 ns`.
  - `blk-forward-another-tuple-is-left-alone`: api deployed too; a
    pause for api leaves web's claim the same node at the same
    revision.
  - `blk-a-gain-under-a-blocker-gets-its-timer` (review focus 3,
    call 6): head `(claim ?c rtt-claim "app" ?a "settled" nil nil)`,
    body the deployed-on goal, `(claim-current ?p)`,
    `(claim-recorded-at ?p ?r) (instant-offset ?r "PT1S" ?g)
    (now ?t) (instant>= ?t ?g)` and `*blk-body*`'s `not`. A pause
    for web from one second before the real clock to a third of a
    second after it, then the deployment: `:timers` 1, and within
    three seconds one current `settled` claim.
  - `union-forward-a-full-pass-tells-the-later-stratum` passes with
    its assertions untouched; its docstring now says the change
    selects tuples (spec §9).
  - The `a-not-rule-` and `nb-` tests of
    `tests/rules/forward-tests.lisp`, whose heads are not temporal,
    pass unchanged: they are the pin that every other rule keeps the
    full path.
- [ ] **Step 2: run them and see them fail.** Expected: the past
  blocker leaves one claim; the timer test reads `:timers` 0.
- [ ] **Step 3: implement.**
- [ ] **Step 4: mutation check.** Send the negated touch to `:full`:
  the past-blocker test keeps one run. Leave the -1 claims out of
  `%blocker-delta`: the retraction leaves two runs. Let the
  scheduler read the blockers: `:timers` 0. Restore each.
- [ ] **Step 5: run the suite and `tests/check-build-warnings.sh`.**
  Expected: all pass, no new warning.
- [ ] **Step 6: commit:**
  `rules: a change under a not selects the tuples it can block (#509)`.

---

### Task 5: the after cases, and the documents

**Files:**
- Modify: `docs/perf-baselines.md`, `docs/rules.md`, `CHANGELOG.md`,
  `docs/vivace-graph-v3-doc.org` (the rules chapter),
  `docs/codebase-notes.md` where it names a changed function,
  `docs/architecture.md` where a figure or a citation names a
  changed path, the spec's §10, and a dated pointer in
  `docs/superpowers/specs/2026-11-04-forward-rules-design.md` §4.2

- [ ] **Step 1: the after rows** of Task 2's two benches on `linux-xen-1`, in
  the same entry, beside the before rows.
- [ ] **Step 2 (session): the measured store's after rows**, on a
  fresh copy, the same steps as Task 2's plus `:history t`. Into
  spec §10 with the before rows, and onto #509.
- [ ] **Step 3: documents.** `docs/rules.md`: "Two negations" says
  what a `not` over a claim means in a sequenced rule (the blocker,
  its envelope, the nanosecond, no extent, #479 unchanged, and that
  the engine reads every matching claim where the text's `if` reads
  one, #515); "Ended runs stay current" gets the two new reasons in
  place of the old one, the readings with their blocker forms, and
  under "What a plain pass does not see" calls 7 and 8; the
  provenance section says a blocker is not a premise; the threshold
  section says the scheduler ignores blockers; and one line that a
  blocker naming no variable of the head selects every tuple the
  rule derives. The changelog states the consumer's change in its
  own words: a sequenced rule with a `not` over a claim no longer
  loses its conclusion when a blocker appears; the conclusion's
  period is cut. The manual in its voice. The forward-rules design:
  one dated line at §4.2 pointing at spec §9.
- [ ] **Step 4: commit:**
  `rules: not over a claim documented, and its cost (#509)`.
- [ ] **Step 5: hand back.** Both branches and their commits; the
  suite's check count before and after; the two existing tests
  edited; the bench rows; the measured store's rows; anything under
  "Calls this plan makes" or "Review focus" that behaved otherwise
  than written; and the two things asked of Kevin: the library's
  merge and push, then this branch's.

---

## After the build (2026-12-02)

Where the branch departs from the plan above:

- **Tasks 3 and 4 are one commit** (3f2900a). With a blocker rule
  sequenced and its blockers' changes still sent to the full path,
  the forward step runs a present pass and misses a change confined
  to the past: `union-forward-a-full-pass-tells-the-later-stratum`
  failed between the two.
- **There is no reason `"<goal> does not name its claim"`.** The
  guard refuses a bare `?` in a rule body before the rule is
  compiled, so the case cannot arise; a `not` that reads a claim and
  is no blocker has the one reason.
- **`blk-blockers-that-overlap-cut-once` uses two producers.** One
  producer's claims of one base tuple may not overlap in a temporal
  family, so two overlapping blockers of one producer cannot exist
  there.
- **The retracted-blocker reading test is its own test,**
  `blk-a-tested-blocker-reads-every-claim`.
- **The bench is committed after the code** (6096895), with its
  before rows measured at 3f1d95d from a separate checkout.
- **Review focus 1 and call 2 were checked before the plan was
  written** (a scratch run at 93b6022), which is where #515 came
  from.

Existing tests edited, two, as the plan names them: the `not` case
of `seq-reasons-name-what-keeps-a-rule-out` with its body, and the
docstring of `union-forward-a-full-pass-tells-the-later-stratum`.

The rules suite: 1,747 checks before the unit, 1,824 after, all
passing on SBCL 2.6.6. `tests/check-build-warnings.sh` reports none;
its first run under a fresh FASL cache counted two of a dependency's
(#513). Eight mutations each failed the test named for them. The
library's suite passes with `extent-difference`, and one mutation of
it fails a test. The spacetime suite, ECL and CCL were not run.

Task 1 and the bench and documents of Tasks 2 and 5 went to
local-agent workers; Tasks 3 and 4 were written in the session.
