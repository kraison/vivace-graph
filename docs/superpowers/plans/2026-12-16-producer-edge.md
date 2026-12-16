# A claim's edge to its producer's record: implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking. On odm the coding tasks go to `local-agent` (CLAUDE.md, "Delegating work").

**Goal:** A claim whose producer names a record in the claim's own store
has a `producer-of` edge to it, written by the claim layer, repaired by
the sweep, and passed by the rules layer from the record it holds (#646).

**Architecture:** A producer prefix is registered to a namespace; the
claim layer's two write paths and its sweep resolve `PREFIX/NAME` to
that namespace's record in the claim's store, as they resolve a
subject. The rules schema registers `rule` and `production`, and a run
passes its record.

**Tech stack:** Common Lisp (SBCL), FiveAM, the engine's spacetime and
rules add-ons.

**Spec:** `docs/superpowers/specs/2026-12-16-producer-edge-design.md`
(sections cited as "spec 4.3" and so on).

## Global constraints

- Lisp: spaces only, 80 columns at most, terse comments that point at
  the spec or #646.
- No host names in this public repo; issues and docs stay
  domain-neutral.
- A link failure never fails or refuses a claim write; only a given
  `:producer-node` that does not match signals (`endpoint-mismatch`).
- What existing readers answer does not change: `node-claims :either`,
  `claim-endpoint :subject`/`:object`, `claim-endpoints`,
  `claims-by-producer`, a device walk with no edge types.
- New names, exactly: `def-producer-namespace`, `producer-of`,
  `make-producer-of`, `:producer-node`, `:producer-links`, the
  `:producer` role; the variable `graph-db::*scope-walk-excluded-edge-types*`.
- Run each task's suite as written in its verify line; never the full
  CI set by hand.

## Review focus

1. A record deleted before a claim names it: index lookups can return a
   deleted node (`find-rule` filters for that), so the write must not
   link to it. Test in Task 1.
2. Two threads writing claims of one producer at once: both commit and
   every claim has its edge, with no endless retries on the shared
   record. Test in Task 1.
3. A registered prefix with a name that names nothing, including one
   with a second `/` (`rule/a/b`): no edge, no error. Test in Task 1.
4. A link claim whose record is created earlier in the same
   transaction: linked, as a vertex claim is. Test in Task 1.
5. More claims than `:limit` whose producer has no record, ahead of a
   claim missing its subject edge: the backfill loop still links it
   (spec 4.5). Test in Task 2.

---

### Task 0: caller audit (session, not delegated)

CLAUDE.md, "Audit the callers before changing what an API answers".
New edges change what an untyped edge read of a claim or a rule record
returns, and the sweep's counts.

- [ ] Search every Lisp repo checked out here (not the live checkouts),
  fresh clones of the private consumers, and GitHub code search for:
  untyped `map-edges`, `outgoing-edges`, `incoming-edges` and walks
  over claims or rule records; `link-claim-endpoints` and what its
  callers do with the counts; `scope-node-set` and device registration
  without edge types; Prolog that walks edges untyped where guarded
  Prolog lets a person or an agent write it.
- [ ] Post the findings on #646 before Task 1's code changes.

### Task 1: the claim layer writes the edge

**Files:** modify `spacetime/claim.lisp`, `spacetime/link.lisp`,
`spacetime/claim-link.lisp`, `spacetime/package.lisp`; create
`tests/spacetime/producer-edge-tests.lisp` and add it last in
`graph-db/spacetime-test`'s components in `graph-db.asd`.

**Interfaces (produces):**
- `(def-producer-namespace prefix namespace)`, a macro: PREFIX a
  string, NAMESPACE a keyword. Registers in `*producer-namespaces*`
  (an `equal` hash table, prefix to namespace). The same pair again:
  no-op. Another namespace for a registered prefix: signals an `error`,
  the table unchanged.
- `(%producer-record-designator producer) => (values namespace name)`
  or nil: the text before the first `/` is the prefix, the rest the
  name; nil for no `/` or an unregistered prefix.
- `producer-of`: `(graph-db:def-edge producer-of () () nil)` beside
  `subject-of`; exported with `make-producer-of`, `producer-of-p`.
- `claim-family-producer-links`: a read-only slot of `claim-family`,
  default true; `def-claim-classes` takes `:producer-links` and passes
  it to `%register-claim-family`.
- `:producer-node`: accepted by every claim constructor (vertex and
  link), stripped by `%strip-endpoint-node-args`, passed to the
  producer step.
- `(%link-producer claim graph given creates)`: spec 4.3 steps 2-4,
  for a claim whose family links producers (its callers check
  `claim-family-producer-links`). Verifies a given node with
  `%verify-endpoint-node`; otherwise `%single-same-store-candidate`,
  skipping a deleted candidate; writes `make-producer-of`; logs and
  swallows any error but a given node's mismatch.
- `%link-claim-at-write` gains `&key producer-node (producer-links t)`
  and calls `%link-producer` with its `creates`; the wrapper
  `def-claim-classes` generates passes `:producer-node` and
  `:producer-links` from `(gethash parent *claim-families*)`.
  `%make-link-claim` calls `%link-producer` after `make-edge`, its
  FAMILY in hand. With `*link-claims-at-write*` nil a given node is
  verified and no edge is written.

Fixture: a store with a source `pe-maker` (namespace `:pe-makers`, key
slot `maker-id`), a thing source, a plain family `pe-claim`, a family
`pe-fact` with `:links t` and one link relation, and a family
`pe-quiet` with `:producer-links nil`;
`(def-producer-namespace "pe-maker" :pe-makers)`. Prefix test names
and helpers `pe-`; grep `tests/spacetime/` first (CLAUDE.md, engine
traps).

- [ ] **Step 1: write the failing tests**, each asserting through
  `claim-endpoint`-free reads (`graph-db:outgoing-edges claim
  :edge-type 'producer-of`), since the reader comes in Task 3:
  - `producer-edge-on-a-unary-claim`, `-on-a-binary-claim`,
    `-on-a-link-claim`: one `producer-of` edge, its `to` the
    `pe-maker` record `"m-1"`, for producer `"pe-maker/m-1"`.
  - `producer-node-given-is-used`: given the record, one edge.
  - `producer-node-given-wrong-signals`: another maker's record, and a
    thing node: `endpoint-mismatch`; nothing committed.
  - `producer-node-given-with-linking-off`: verified (a wrong one
    signals), no edge written.
  - `producer-record-made-in-the-same-transaction`: vertex and link
    claim both linked.
  - `no-edge-without-a-record`: no record `"m-9"`; producer
    `"pe-maker/a/b"`; an unregistered prefix `"other/m-1"`; a producer
    with no `/`: no edge, each write succeeds.
  - `no-edge-to-a-deleted-record`: record deleted in an earlier
    transaction, then a claim naming it: no live edge.
  - `a-family-that-opts-out`: a `pe-quiet` claim: no edge.
  - `producer-edges-under-concurrent-writers`: two threads, each 10
    transactions of 5 claims of producer `"pe-maker/m-1"`: no error,
    100 claims, 100 edges.
  - `producer-edge-on-the-memory-backend`; `producer-edge-survives-
    snapshot-and-replay`: the edge is there after each.
  - `def-producer-namespace-again`: same pair no-op; another namespace
    signals and `"pe-maker"` still maps to `:pe-makers`.
- [ ] **Step 2:** run them; they fail (undefined `producer-of`).
- [ ] **Step 3:** implement the interfaces above.
- [ ] **Step 4:** verify: `tests/run-system-tests.sh
  graph-db/spacetime-test` exits 0.
- [ ] **Step 5:** commit: `spacetime: a claim's edge to its producer's
  record (#646)`.

### Task 2: the sweep links it

**Files:** modify `spacetime/link.lisp`; tests in
`tests/spacetime/producer-edge-tests.lisp`.

**Interfaces:** consumes Task 1's `%producer-record-designator`,
`claim-family-producer-links`, `make-producer-of`. Changes, spec 4.5:
- `%missing-endpoints claim graph &key producer-links producer-memo`
  gains a producer entry `(#'make-producer-of producer-of :resolved
  NODE-ID)`: only when the prefix is registered, PRODUCER-LINKS is
  true (the family's flag, which `%sweep-collect` reads per parent),
  the claim has no live `producer-of` edge, and the record exists in
  GRAPH, looked up once per producer string in PRODUCER-MEMO (an
  `equal` table for the call). `%sweep-resolve` puts a `:resolved`
  entry in the plan as it is.
- `%sweep-collect` also visits each family's link claims (via
  `map-edges` over the family's link classes), collecting the producer
  entry only.
- `%sweep-write` reads the claim with `graph-db:lookup-edge-end`, so a
  link claim is found.

- [ ] **Step 1: failing tests:**
  - `sweep-links-a-producer-edge`: claims written with
    `*link-claims-at-write*` nil (vertex and link), then
    `link-claim-endpoints`: each has its edge; LINKED counts them.
  - `sweep-links-a-claim-written-before-its-record`.
  - `sweep-again-links-nothing`: second call LINKED 0.
  - `sweep-skips-an-opted-out-family`.
  - `sweep-ignores-a-producer-without-a-record`: such claims add
    nothing to LINKED, UNRESOLVED or AMBIGUOUS.
  - `sweep-does-not-stall-on-producers-without-records`: 30 claims
    whose producer has no record, written first, then one claim with
    linking off whose subject resolves; the loop `(loop (multiple-value-
    bind (linked u a s more) (link-claim-endpoints g :limit 10) (unless
    (and more (plusp linked)) (return))))` ends with that claim's
    `subject-of` edge written.
  - `sweep-relinks-to-a-record-made-again`: record deleted and made
    again under the same name: a fresh live edge.
- [ ] **Step 2:** run; they fail.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** verify: `tests/run-system-tests.sh
  graph-db/spacetime-test` exits 0.
- [ ] **Step 5:** commit: `spacetime: the sweep links a claim's
  producer edge (#646)`.

### Task 3: reading it, and the device walk

**Files:** modify `spacetime/claim-query.lisp`, `replication.lisp`,
`spacetime/claim.lisp` (one `pushnew`); tests in
`tests/spacetime/producer-edge-tests.lisp` and
`tests/peer-scope-tests.lisp`.

**Interfaces (produces):**
- `claim-endpoint claim :producer` => the record or nil (spec 4.6);
  `claim-endpoints` unchanged.
- `node-claims node :role :producer` => claims whose `producer-of`
  edge ends at NODE, with every existing filter; `:either` unchanged.
- `(defvar *scope-walk-excluded-edge-types* '())` in `replication.lisp`:
  edge types `scope-node-set` skips when EDGE-TYPES is nil.
  `scope-node-set` then reads adjacency with `map-edges ... :exclude-
  edge-types` (outgoing and incoming); with EDGE-TYPES given it
  follows exactly those. `spacetime/claim.lisp` does `(pushnew
  'producer-of graph-db::*scope-walk-excluded-edge-types*)`.

- [ ] **Step 1: failing tests:**
  - `claim-endpoint-producer`: the record; nil without one; nil after
    the record is deleted.
  - `node-claims-by-producer`: the record's claims, with `:family`,
    `:current` and `:limit`; `:either` on a node that is both a
    subject and a producer record returns only its subject and object
    claims.
  - `device-walk-skips-producer-edges-by-default`: `scope-node-set`
    from a claim with no edge types: the claim and its thing, not
    the `producer-of` edge, the record, or the record's other claims.
  - `device-walk-follows-producer-edges-when-named`: with
    `'(subject-of producer-of)`: the edge and the record are in the
    sets.
  - `scope-walk-excluded-types` (in `tests/peer-scope-tests.lisp`, the
    main suite, no claims): binding the variable to `'(g-knows)`
    hides `g-knows` from a walk with no edge types; naming it in
    EDGE-TYPES follows it.
- [ ] **Step 2:** run; they fail.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** verify: `tests/run-system-tests.sh
  graph-db/spacetime-test && tests/run-suite.sh peer-scope-suite` exit 0.
- [ ] **Step 5:** commit: `spacetime: read a claim's producer record;
  a device walk skips it by default (#646)`.

### Task 4: the rules layer

**Files:** modify `rules/schema.lisp`, `rules/run.lisp`; create
`tests/rules/producer-edge-tests.lisp`, last in `graph-db/rules-test`'s
components.

**Interfaces:** consumes Tasks 1 and 3. Changes, spec 5:
- `def-rules-schema` expands to `(def-producer-namespace "rule"
  :rule)`, `(def-producer-namespace "production" :production)`, and
  `def-claim-classes derivation ... :producer-links nil`.
- `(%producer-record graph compiled)` => the stored RULE or PRODUCTION
  record for COMPILED's spec (`find-production` for a production spec,
  else `find-rule`), or nil. Called once per writer call in the two
  derived-claim writers (`rules/run.lisp`, the `apply ctor` forms near
  lines 821 and 1112), which pass `:producer-node` when it is non-nil.
  The derivation writer (`make-derivation-binary`, near line 927) is
  unchanged.

- [ ] **Step 1: failing tests** (fixtures as `tests/rules/link-tests.lisp`
  and, for productions, `tests/rules/forward-tests.lisp`; prefix `rpe-`):
  - `a-derived-claim-has-its-rule-edge`: after `run-rule` on a stored
    rule, each derived claim's `claim-endpoint :producer` is the RULE
    record; `node-claims rule :role :producer` returns them all.
  - `a-derived-link-claim-has-its-rule-edge`: same, the head a link
    relation.
  - `derivation-records-have-no-producer-edge`.
  - `an-image-only-rule-writes-no-edge`: a `def-rule` never stored.
  - `a-new-version-keeps-the-edges`: copy, set version, save, run
    again: the same record, every claim linked.
  - `a-retired-rule-keeps-its-edges`.
  - `a-firing-has-its-production-edge`, and
    `a-retired-productions-firings-lose-their-edge`:
    `claim-endpoint :producer` nil, `claims-by-producer` still finds
    them.
  - `prolog-reaches-a-claims-rule`: `(outgoing-edges ?c producer-of ?e
    ?r)` from a derived claim binds ?r to the RULE record.
- [ ] **Step 2:** run; they fail.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** verify: `tests/run-system-tests.sh graph-db/rules-test
  graph-db/spacetime-test` exits 0.
- [ ] **Step 5:** commit: `rules: a run passes its record; derivation
  records opt out (#646)`.

### Task 5: the bench on the built engine (session)

**Files:** `tests/perf/rule-edge-bench.lisp`, `tests/perf/results/`,
`docs/perf-baselines.md`.

- [ ] Ways become (spec 11): **name**, a family `rr-quiet` declared
  `:producer-links nil`; **given**, `:producer-node` the record;
  **found**, the engine's own lookup. A case `rr-run`: `run-rule` over
  2,000 premises, its family linked and opted out by turns, reported.
- [ ] Three rounds, fresh images, ways rotated. Gate: given at or above
  0.74 of name in every run, found at or above 0.70.
- [ ] Figures in `docs/perf-baselines.md` and on #646; commit.

### Task 6: documents (session)

- [ ] `docs/vivace-graph-v3-doc.org`: the claim layer's linking
  (registration, the edge, the opt-out, the sweep, the readers) and the
  replication chapter's device edge types.
- [ ] `docs/rules.md`: a run's edge, derivation's opt-out, retirement.
- [ ] `docs/architecture.md` and the claim figure (`diagrams` skill).
- [ ] `docs/codebase-notes.md`: a claim's rule, the efficient read;
  its name test stays green (`tests/run-suite.sh` for that test).
- [ ] `CHANGELOG.md` under Unreleased, with the upgrade note: run
  `link-claim-endpoints` once.
- [ ] `docs/porting-to-link-claims.md` (#635): a derived claim's rule.
- [ ] Commit.

### Task 7: the branch (session)

- [ ] `tests/coverage.sh` on the spacetime and rules systems, then
  `tests/coverage-report.py changed DIR experiment`: a test or a
  reason for each line.
- [ ] Mutation check: remove the producer step's call in
  `%link-claim-at-write`, then the opt-out test, then the walk's
  exclusion; watch the owning tests fail; restore by editing.
- [ ] `tests/check-build-warnings.sh`; the main, spacetime and rules
  suites once on the final commit.
- [ ] A reviewer worker over `experiment..rule-edge-646` with the
  spec; check each finding.
- [ ] `Ready for review:` on #646 with `git diff experiment...rule-edge-646`.
