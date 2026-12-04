# The union across derivations (#509, unit 2): implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use
> superpowers:subagent-driven-development (recommended) or
> superpowers:executing-plans to implement this plan task-by-task.
> Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** several derivations of one head in a temporal claim family
become runs that do not overlap, in every evaluation path, instead of
a refusal at commit.

**Architecture:** `cl-temporal-extent` gains `extent-union`. In the
engine, `%desired` merges the solutions of one base tuple into runs.
A run can only be computed from all of a tuple's derivations, so the
two delta paths stop reconciling what the delta reached and instead
name the base tuples it touched; one function, the tuple reconcile,
re-derives each with its head bound and reconciles every claim the
producer holds for it.

**Tech stack:** Common Lisp (SBCL to verify), FiveAM,
`cl-temporal-extent` 0.4.0.

**Spec:** `docs/superpowers/specs/2026-12-01-derived-claim-validity-design.md`,
§4, §7, and the U2 lines of §11 and §15. Units 3 and 4 get their own
plans.

## Global constraints

- **Two repositories, in order.** Task 1 is in
  `~/work/cl-temporal-extent` (public, default branch `master`;
  read its README and CHANGELOG first), on branch
  `feat/extent-union`. Tasks 2 to 4 are in this repository on branch
  `union-509` from `experiment`, in `.worktrees/union-509`.
- **The engine's tests load the library from its checkout's working
  tree**, and CI clones the library's `master` from GitHub. So Task 1
  must be merged into the library's local `master` before Task 2 can
  run, and pushed before this repository's branch is pushed. Both are
  Kevin's to say; the plan stops and asks at each.
- One commit per task. No push and no merge without Kevin's word.
- Lisp: spaces only, 80 columns hard, terse comments that point at
  the spec section.
- Engine tests: one with `tests/rules/run-test.sh TEST-NAME`, the
  suite with `tests/rules/run-test.sh RULES-SUITE`, with
  `XDG_CACHE_HOME=$HOME/.cache/vg-union-509`. Never the full
  repository suite by hand.
- New test and helper names in `tests/rules/` start `union-`; local
  variables are named plainly. `rg` finds no earlier use of a new
  name.
- Scope: a **merging rule** is one whose head family is temporal,
  whose policy is `:premises` or `:stated`, and whose stratum is not
  recursive. Everything else behaves exactly as before: non-temporal
  families (ruling T4-R3 stands there), `:none`, recursive strata.
- An existing test may be edited only where this plan names it.
- Public repositories: nothing about who consumes the engine.

## Review focus

Inputs the spec implies and no acceptance line names, most likely
first. Each has its test in the task named.

1. Two runs bridged by a third derivation that arrives later: one
   claim is extended, the other retracted, and no instant is covered
   twice. Task 3.
2. A run whose only derivation is lost while a second run of the
   same tuple stands: only the first is retracted. Task 3.
3. Three derivations where the first and third abut the second but
   not each other: one run, whatever order the solutions arrive in.
   Task 2.
4. A merging rule read by a later stratum: the later rule sees the
   merged run in the same forward step. Task 3.
5. A tuple with a hundred derivations: the tuple reconcile's cost is
   recorded, not asserted. Task 4.

---

### Task 1: `extent-union` in `cl-temporal-extent`

**Files** (in `~/work/cl-temporal-extent`):
- Modify: `src/allen.lisp`, `src/package.lisp`,
  `cl-temporal-extent.asd` (version `0.4.0`), `CHANGELOG.md`,
  `README.md`
- Test: `tests/allen-tests.lisp`, `tests/property-tests.lisp`

**Interfaces:**
- Produces:
  `(extent-union a b &key (gap-nsec 0) precision semantics standing)
  => extent or NIL`, exported.
  - NIL when A and B are certainly disjoint **and** more than
    GAP-NSEC nanoseconds lie between the latest end of the earlier
    one and the earliest start of the later one.
  - Otherwise the extent from the earlier start to the later end,
    coordinate-wise on the effective bounds: the earlier earliest and
    the earlier latest of the two starts; the later earliest and the
    later latest of the two ends.
  - **If either end is unknown (`bound-unknown-p`), the result's end
    is `(unknown-bound)`**: an open period stays open in the form an
    open extent already has. (Intersection gives a range there; a
    union must not.)
  - An instant only when both are instants with equal bounds;
    otherwise an interval.
  - PRECISION defaults to the coarser, SEMANTICS and STANDING to A's,
    as `extent-intersection`. `TYPE-ERROR` on a non-extent.

- [ ] **Step 1: write the failing tests.** In `allen-tests.lisp`,
  each as its own test, with exact bounds on 2026 dates:
  overlap (`[Jan 1, Mar 31]` and `[Mar 1, Jun 30]` give
  `[Jan 1, Jun 30]`); containment (the container); meeting (shared
  boundary instant: one interval); a 1 ns gap is NIL at
  `:gap-nsec 0` and one interval at `:gap-nsec 1`; a 2 ns gap is NIL
  at `:gap-nsec 1`; an unknown end on either argument gives an
  unknown end; a fuzzy start (earliest and latest differ) combines
  coordinate-wise; two equal instants give an instant; a non-extent
  signals `type-error`; the keyword defaults. In
  `property-tests.lisp`: for random pairs, the union when non-NIL is
  the same extent for `(a b)` and `(b a)` by bounds, and neither
  argument's effective start is before the union's nor its end after.
- [ ] **Step 2: run the library's suite and see them fail** (the
  README says how). Expected: undefined function `extent-union`.
- [ ] **Step 3: implement** beside `extent-intersection`, with
  `%earlier-start` and `%later-end` as the mirrors of `%later-start`
  and `%earlier-end`.
- [ ] **Step 4: run the suite.** Expected: all pass.
- [ ] **Step 5: document.** CHANGELOG entry under Unreleased; the
  README's function list; the `.asd` version.
- [ ] **Step 6: commit** on `feat/extent-union`:
  `feat(allen): extent-union, the smallest extent covering two that touch`.
- [ ] **Step 7: stop.** Report the branch. Kevin says when it is
  merged into the library's `master`, and when it is pushed.

---

### Task 2: `%desired` merges a tuple's solutions into runs

**Files:**
- Modify: `rules/run.lisp` (`%desired`, new `%merging-rule-p`,
  `%base-tuple-key`, `%merge-runs`), `graph-db.asd` (the library
  floor `"0.4.0"`; `(:file "union-tests")` after
  `"stated-period-tests"`)
- Create: `tests/rules/union-tests.lisp`
- Modify: `tests/rules/stated-period-tests.lisp`
  (`stated-overlapping-periods-are-refused-until-the-union` only)

**Interfaces:**
- Consumes: `temporal-extent:extent-union` (Task 1).
- Produces:
  - `(%merging-rule-p compiled) => boolean`: the definition under
    "Scope" above.
  - `(%base-tuple-key sns skey rel ons okey) => list`: a dedupe key
    less its start; EQUAL-comparable.
  - `(%merge-runs entries) => entries`: ENTRIES are
    `(ARGS . PREMISES)` conses of one base tuple, ARGS a plist with
    `:extent`. Sorted by start, each merged into the run before it
    when `extent-union` with `:gap-nsec 1 :semantics :validity
    :standing :inferred` is non-NIL; the run's premises are
    `%merge-premise-refs` of the merged entries. The result does not
    depend on the order of ENTRIES.
  - `%desired`, for a merging rule: solutions are collected per base
    tuple, merged with `%merge-runs`, and only then keyed by
    `%dedupe-key`, so its table and order are over runs. For any
    other rule it is byte-for-byte what it is now.

- [ ] **Step 1: write the failing tests** in `union-tests.lisp`.
  Fixture: a helper `union-deploy (g app host from &optional to)`
  writing one `rtt-claim` `(:app . APP) "deployed-on" (:host . HOST)`
  over `[from, to]`, open when TO is NIL, producer `"deploy"`; and
  the rule "up", head `(claim ?c rtt-claim "app" ?a "up" nil nil)`,
  body `(claim ?p rtt-claim "app" ?a "deployed-on" "host" ?h)
  (claim-current ?p)`: an app is up while it is deployed on any host.
  Tests, by `run-rule` from scratch:
  - `union-overlapping-derivations-are-one-run`: web on h1 `[Feb 1,
    Apr 30]` and on h2 `[Mar 1, Jun 30]`: derived 1, extent `[Feb 1,
    Jun 30]`, `premises-of` 2.
  - `union-a-gap-makes-two-runs`: h1 `[Feb 1, Feb 28]`, h2 `[Apr 1,
    Apr 30]`: derived 2, both current, the two extents exactly.
  - `union-abutting-derivations-are-one-run`: h1 ends one nanosecond
    before h2 begins: derived 1.
  - `union-does-not-depend-on-order` (review focus 3): three
    deployments where the first and third abut the second but not
    each other, written in each of the six orders into six stores:
    one run each time, the same bounds.
  - `union-an-open-run-absorbs-later-ones`: h1 from Feb 1, open; h2
    `[Mar 1, Mar 31]`: derived 1, start Feb 1, end `bound-unknown-p`.
  - `union-leaves-a-non-temporal-family-alone`: the same rule with
    head family `rt-claim`: derived 1 and the extent is the first
    solution's (ruling T4-R3), as before this unit.
  - In `stated-period-tests.lisp`, rewrite
    `stated-overlapping-periods-are-refused-until-the-union` as
    `stated-overlapping-periods-are-one-run`: after `stated-seed`,
    the rule with `:valid-to nil` reports `:derived`, derived 1, one
    claim from Mar 1 with an unknown end, citing all three digests.
- [ ] **Step 2: run them and see them fail.** Expected: `:refused`
  for overlapping validity, or derived 2 where 1 is wanted.
- [ ] **Step 3: implement.**
- [ ] **Step 4: mutation check.** Make `%merging-rule-p` return NIL:
  the first test fails. Pass `:gap-nsec 0`: the abutting test fails.
  Restore both.
- [ ] **Step 5: run the suite.** Expected: all pass. A forward-mode
  test that now fails is expected only if it derives several
  solutions of one temporal tuple; list any such test in the hand
  back instead of editing it: Task 3 owns that path.
- [ ] **Step 6: commit:**
  `rules: one base tuple's derivations merge into runs (#509)`.

---

### Task 3: the tuple reconcile on the delta paths

**Files:**
- Modify: `rules/run.lisp` (`%rederive-dependents`, the
  forward-delta branch of `%run-stratum`, new `%tuple-claims`,
  `%reconcile-tuples`)
- Modify: `tests/rules/union-tests.lisp`

**Interfaces:**
- Consumes: `%merging-rule-p`, `%base-tuple-key`, the merging
  `%desired` (Task 2); `%head-binding-goals`, `%reconcile-claims`
  with `:sweep-keys`, `%reconcile-provenance`.
- Produces:
  - `(%tuple-claims graph compiled sns skey ons okey) => claims`:
    every claim of COMPILED's producer and relation for that base
    tuple, current or retracted.
  - `(%reconcile-tuples graph compiled tuples) => rule-report`, path
    `:targeted`: for each base tuple of TUPLES, `%desired` with the
    head bound to it, and a sweep set holding the dedupe key of every
    current claim `%tuple-claims` returns; then one
    `%reconcile-claims` and one `%reconcile-provenance` over all of
    them, in one transaction, with the refusals
    `%rederive-dependents` reports today.
  - `%rederive-dependents`, for a merging rule, maps its claims to
    their base tuples and calls `%reconcile-tuples`.
  - In `%run-stratum` with a forward delta, a merging rule's delta
    solutions are not reconciled directly: their heads are collected
    as base tuples and given to `%reconcile-tuples`. What that
    constructs, re-opens or retracts joins the delta the later strata
    see, as the direct path's writes do.

- [ ] **Step 1: write the failing tests**, each under
  `enable-forward-rules` with the rule "up" stored first, ending in
  `(is-true (run-rules-is-quiet g))`:
  - `union-forward-a-second-derivation-extends-the-run`: h1 `[Feb 1,
    Apr 30]` committed, then h2 `[Mar 1, Jun 30]`: one current claim
    `[Feb 1, Jun 30]`, the same claim id as after the first commit.
  - `union-forward-a-bridge-merges-two-runs` (review focus 1): h1
    `[Feb 1, Feb 28]` and h2 `[Apr 1, Apr 30]` give two claims; h3
    `[Feb 15, Apr 15]` leaves one current claim `[Feb 1, Apr 30]`
    (the February claim's id) and the April claim retracted.
  - `union-forward-late-data-extends-backwards`: h1 `[Mar 1, Mar
    31]`, then h2 `[Feb 1, Mar 15]`: one current claim from Feb 1;
    the March-start claim retracted; `premises-of` the current claim
    is 2.
  - `union-forward-losing-one-run-keeps-the-other` (review focus 2):
    two runs with a gap; retracting the first run's premise retracts
    that claim only.
  - `union-forward-losing-a-bridge-splits-the-run`: after the bridge
    test, retracting h3's deployment gives two current claims again.
  - `union-forward-a-later-stratum-sees-the-run` (review focus 4): a
    second rule "served", head `(claim ?c rtt-claim "app" ?a "served"
    nil nil)`, body `(claim ?u rtt-claim "app" ?a "up" nil nil)
    (claim-current ?u)`: after the bridge commit one current "served"
    claim `[Feb 1, Apr 30]`.
- [ ] **Step 2: run them and see them fail.** Expected: a forward
  failure for overlapping validity, or two claims where one is
  wanted.
- [ ] **Step 3: implement.**
- [ ] **Step 4: mutation check.** Route a merging rule's delta
  solutions to the direct reconcile again: the bridge test fails.
  Empty `%tuple-claims`' result: the late-data test fails. Restore.
- [ ] **Step 5: run the suite and `tests/check-build-warnings.sh`.**
  Expected: all pass, no new warning.
- [ ] **Step 6: commit:**
  `rules: delta paths reconcile a merging rule's base tuples (#509)`.

---

### Task 4: the cost, and the documents

**Files:**
- Modify: `tests/perf/rules-bench.lisp`, `docs/perf-baselines.md`
- Modify: `docs/rules.md` ("Validity of a derived claim", the
  lost-derivations table, "Forward evaluation"), `CHANGELOG.md`,
  `docs/vivace-graph-v3-doc.org` (the rules chapter), a dated pointer
  in `docs/superpowers/specs/2026-11-04-forward-rules-design.md` §4

- [ ] **Step 1: the bench.** `bench-union-forward-step`: a store
  with the rule "up" and one app whose tuple has N deployments
  (N = 1, 10, 100) that all overlap; time one forward step that adds
  a deployment, median of five. Record on `linux-xen-1`: the same three steps
  for a rule that is not merging (head family `rt-claim`) as the
  "before" row, and the merging rule as the "after" row, in
  `docs/perf-baselines.md` in the form the file already uses (review
  focus 5).
- [ ] **Step 2: documents.** `docs/rules.md`: the union and the
  tuple reconcile, where T4-R3 still applies, and that a run's
  identity moves when runs merge (spec §7.3). The manual and the
  changelog in their own voices. The forward-rules design: one dated
  line pointing at the spec's §4 and §7.
- [ ] **Step 3: commit:**
  `rules: the tuple reconcile's cost, and the union documented (#509)`.
- [ ] **Step 4: hand back.** The branch, its commits, the suite's
  check count before and after, the three bench rows, and anything in
  "Review focus" that behaved otherwise than written.
