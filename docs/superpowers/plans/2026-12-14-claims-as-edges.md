# Claims as edges: implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use
> superpowers:executing-plans to implement this plan task by task.
> Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** a binary claim whose two ends are nodes is stored as an edge
between them, read by everything that reads claims, with numbers for
the old and the new representation from one bench.

**Architecture:** a claim family declared with `:links t` gets a
mix-in parent, a mix-in for the object side, its two vertex classes,
and a link edge class under which each link relation is an edge class
named by the relation. Indexes and constraints sit on the mix-ins, so
one index covers both kinds. The walk's "holds now" test is a method
on `active-edge-p`.

**Tech stack:** Common Lisp (SBCL), FiveAM, the repository's own perf
harness (`tests/perf/`).

**Spec:** `docs/superpowers/specs/2026-12-14-claims-as-edges-design.md`
(approved by Kevin, 2026-12-14). Section numbers below are the spec's.

**Execution:** native, in the session (Kevin: "write the plan and
execute it"; the spec's §7 keeps engine core out of worker hands).

## Global constraints

- Branch `claim-edges-630`, worktree
  `.worktrees/claim-edges-630`. One commit per task. No push, no
  merge: both need Kevin's word.
- A family without `:links` expands exactly as today. Existing tests
  pass unchanged for it.
- Lisp: spaces only, hard 80 columns, terse comments that point to
  the spec or the issue.
- Public repository: no host names, no private project names, in
  code, comments, tests, reports, report file names or commits. The
  perf report's host is the alias the harness prints.
- Every fix's test is watched failing with the fix removed. Each new
  test that looks a node up twice binds `graph-db::*cache-enabled*`
  to nil.
- FiveAM names are symbols in one package per suite: grep the suite's
  directory before naming a test or a helper.
- One SBCL build of this tree at a time. A suite that runs longer
  than ten minutes goes under `systemd-run --user
  --setenv=PATH="$PATH"`.
- Before each commit: `tests/run-suite.sh` for the suites the task
  touched. The spacetime and rules suites before any commit of tasks
  3 to 9.
- ECL is not run; `#+ecl` arms are kept; the handoff says so.

## Review focus

1. **A link claim written and read inside one open transaction**,
   with its end nodes created in the same transaction: the write
   finds the ends, and a reader in that transaction sees the claim.
   (Task 5, `link-claim-in-its-own-transaction`.)
2. **A vertex lookup of an edge claim's id** with the node cache on
   and off: no reader treats an edge as a vertex claim or loses it.
   (Task 6, `claim-lookup-by-id-takes-either-kind`.)
3. **A temporal family's link**: two periods of one link are two
   edges between one pair; the disjointness validator compares them;
   a walk yields only the one valid at the instant. (Task 7,
   `walk-yields-the-period-that-holds`.)
4. **A retracted link claim after a rebuild and a reopen** is still
   found by the history readers and still counted as not current: a
   rebuilt index equals a live-maintained one. (Task 2,
   `rebuilt-index-keeps-an-edge-the-walk-hides`; Task 7,
   `retracted-link-survives-reopen`.)
5. **A relation whose name is already a class that is not a link**
   (a vertex type, a CL symbol's class): it is not a link, and a
   declaration that would collide is refused. (Task 4,
   `link-name-collision-is-refused`.)

---

## File structure

| File | Responsibility | Tasks |
|---|---|---|
| `tests/perf/claim-edges-bench.lisp` (new) | the three-way bench | 1, 10 |
| `node-class.lisp` | `map-nodes-inheriting`: scan every registered type under an owner that is not itself a type | 2 |
| `index.lisp`, `unique-constraint.lisp`, `count-index.lisp`, `value-constraint.lisp` | builds, rebuilds and audits use it | 2 |
| `tests/mixin-owner-tests.lisp` (new) | #631's tests | 2 |
| `spacetime/claim.lisp` | the family record, the `:links` expansion | 3 |
| `spacetime/claim-link.lisp` (new) | `def-claim-link`, its run-time twin, the constructor, representation rules, the walk, the delete guard | 4, 5, 7 |
| `spacetime/claim-query.lisp`, `functors.lisp`, `link.lisp`, `membership.lisp`, `temporal.lisp`, `register.lisp` | readers and validators take either kind | 6 |
| `tests/spacetime/claim-link-tests.lisp` (new) | tasks 3 to 7 | 3-7 |
| `rules/facts.lisp`, `run.lisp`, `compile.lisp`, `delta.lisp`, `standing.lisp` | the rules layer over link claims | 8 |
| `tests/rules/link-tests.lisp` (new) | task 8 | 8 |
| `tests/spacetime/adopt-links.sh` (new) | the two-image adoption test | 9 |
| docs (spec §9) | | 11 |

---

### Task 1: the bench, two ways, and its "before"

**Files:** create `tests/perf/claim-edges-bench.lisp`; modify
`graph-db.asd` (perf-test components, after `spacetime-bench`),
`tests/perf/benchmarks.lisp` (`run-perf`'s list), `tests/perf/package.lisp`
if it exports bench names; create
`tests/perf/results/claim-edges-630-before-<alias>-<sha>.report`;
modify `docs/perf-baselines.md`.

**Interfaces — produces:** `bench-claim-edges`, labels
`ce-<way>-<case>` with `<way>` one of `keys`, `linked` (task 10 adds
`edges`) and `<case>` one of `writes`, `bytes-per-claim`, `one-hop`,
`three-hop`, `untyped-hop` (a node's out-edges of any type),
`retract-reassert`, `claim7-subject`, `claim7-object`,
`rule-first-run`, `forward-step`, `premises`, `dependents`.

- [ ] **Step 1:** own graph name `:graph-db-perf-claim-edges`, own
  source `ce-thing` (namespace `:ce-things`), own family `ce-claim`,
  the rules schema declared in it. N things, M relationships, K read
  keys, by `scale` as `bench-claim-linking` sizes them. Relationship
  `j` joins thing `j mod N` to thing `(7j+1) mod N`, relation one of
  three by `j mod 3`.
- [ ] **Step 2:** the `keys` way writes with
  `*link-claims-at-write*` nil; the `linked` way with it on. Each hop
  case answers "the other ends that hold now": current, a presence
  standing, validity covering now. `keys` reads `claims-touching`
  with `:relation` and `:current` and yields object keys; `linked`
  reads `node-claims` and `claim-endpoint :object`.
- [ ] **Step 3:** `bytes-per-claim` is the store's allocated bytes
  (heap and indexes regions, by the allocator's own counters) after
  the writes minus before, over M.
- [ ] **Step 4:** the two `claim7` cases run a guarded query; the
  rule cases install one rule whose body reads the relation and time
  `run-rule` and one `forward-step` after a single new claim;
  `premises` and `dependents` time `premises-of` and `dependents-of`
  over K derived claims.
- [ ] **Step 5:** run it once through `run-perf-only` to see every
  label print. Commit the bench.
- [ ] **Step 6:** the before. Three runs by turns in a fresh image
  each, on a quiet machine (check the load first); commit the third
  report; add the entry under "Cases with a reason of their own" in
  `docs/perf-baselines.md` with all three runs' figures. Commit.

### Task 2: core — a build for an owner that is not a node type (#631)

**Files:** `node-class.lisp`, `index.lisp` (`%build-index-for-spec`),
`unique-constraint.lisp` (the two typed builds, the audit),
`count-index.lisp` (the typed build and rebuild),
`value-constraint.lisp` (`check-value-constraints`); create
`tests/mixin-owner-tests.lisp`, add it to `graph-db/test`.

**Interfaces — produces:**
`(map-nodes-inheriting fn graph owner)`: calls FN on every live node
of OWNER's kind when OWNER is a registered vertex or edge type in
GRAPH (as today, subclasses included), else on every node of each
registered vertex type and edge type in GRAPH that is a subclass of
OWNER. Edges are read past the liveness test (`:include-deleted-p
t`); FN's callers already skip a deleted node.

- [ ] **Step 1: failing tests**, one per declaration form
  (`def-index`, `def-unique`, `def-count-index`, `ensure-index`,
  `ensure-unique`), each declared on a mix-in after one vertex and
  one edge inheriting it exist: the lookup finds both, a strict
  `def-unique` over an existing duplicate signals, the count is 2.
  Each again after `close-graph` and `open-graph`.
  `rebuilt-index-keeps-an-edge-the-walk-hides`: an edge whose
  end vertex is deleted is in a rebuilt index as it is in a
  live-maintained one. `check-value-constraints` reports a violating
  edge.
- [ ] **Step 2:** watch them fail (empty lookups, count 0).
- [ ] **Step 3:** implement `map-nodes-inheriting` and use it in the
  five places.
- [ ] **Step 4:** the new tests pass; run the index, unique, count
  and value-constraint suites and the main suite's
  `late-declaration` tests.
- [ ] **Step 5:** the query guard's name whitelist and the GUI's
  schema summary: test whether a slot inherited from a mix-in is
  listed for a type; fix each that is not. The schema digest is left
  as it is (spec §10) and a note says so.
- [ ] **Step 6:** commit; comment on #631 with the commit.

### Task 3: the family record and the `:links` expansion

**Files:** `spacetime/claim.lisp`, `spacetime/package.lisp`,
`spacetime/conditions.lisp`; create
`tests/spacetime/claim-link-tests.lisp`, add to the test system.

**Interfaces — produces:**
- `(claim-family-object family)`: the class every arity test and
  object-side read goes by. The binary vertex class for a family
  without `:links`; `P-OBJECT` with it.
- `(claim-family-link family)`: `P-LINK`, or NIL.
- `(claim-family-vertex-types family)`: the vertex types a scan
  names: `(P)` without `:links`, `(P-UNARY P-BINARY)` with.
- `claim-family-binary` stays the binary vertex class, for
  construction only.
- `def-claim-classes … :links t` emits the classes and owners of
  spec §5.1 with today's declaration names, and the `save :before`
  method on `P`.

- [ ] **Step 1: failing tests** on a fixture family `cl-fact` with
  `:links t`: the class precedence of each of the five classes; a
  unary and a binary vertex claim are written and found by subject;
  `claim-family-object` and `-link` answer as above for it and for an
  old-form family declared beside it in the same image; the standing
  vocabulary refuses a bad standing on
  a `cl-fact-link` subclass made by hand.
- [ ] **Step 2:** watch them fail. **Step 3:** implement. The family
  record is a `defstruct` with read-only slots and one constructor
  (no `setf` of a struct accessor: ECL). `%register-claim-family`
  treats a change of form as `claim-family-conflict`.
- [ ] **Step 4:** the spacetime suite passes whole. Commit.

### Task 4: declaring a link relation, and one representation per relation

**Files:** create `spacetime/claim-link.lisp` (in the system after
`claim-query`); `spacetime/conditions.lisp`, `package.lisp`.

**Interfaces — produces:**
- `(def-claim-link family name &key slots)` and
  `(create-claim-link family name &key slots graph)`: an edge class
  NAME under the family's link class, in the package of the family's
  parent, in the family's store.
- `(claim-link-class family relation)`: the link class for the
  relation string, or NIL. Reads the class hierarchy only: the class
  named `(string-upcase relation)` in the parent's package, when it
  is a subclass of `(claim-family-link family)`.
- `(claim-link-relation class)`: the relation string of a link
  class.
- condition `claim-representation-violation` (`:claim`, `:relation`,
  `:reason` one of `:link-relation-as-vertex`, `:relation-mismatch`,
  `:relation-has-vertex-claims`), signalled at commit by a validator
  on `*commit-validators*`, with a `peer-refusal-text` method like
  the other validators'.
- condition `claim-link-conflict` at declaration (the name is a class
  that is not a link of this family).

- [ ] **Step 1: failing tests:** a declared relation answers its
  class and an undeclared one NIL; `link-name-collision-is-refused`
  (a vertex type's name; another family's link in the same package);
  a binary vertex claim of a link relation is refused at commit; a
  link edge whose `relation` slot differs is refused; in a store
  that holds vertex claims of a relation, the first edge of that
  relation's class is refused, and in a store that holds none it is
  written; the run-time twin after `close-graph`, a fresh
  `materialize-schema` and `open-graph` still answers its class.
- [ ] **Step 2-4:** fail, implement, pass. The "first edge in this
  store" test asks once per class and store and remembers the
  answer in an image-side table keyed by graph. Commit.

### Task 5: writing

**Files:** `spacetime/claim-link.lisp`, `claim.lisp` (the arity
constructors' wrapper is shared), `conditions.lisp`.

**Interfaces — produces:**
- `(make-claim family &rest args)`: FAMILY is the parent name; ARGS
  as `MAKE-P-BINARY` takes them (`:object-namespace`/`:object-key`
  absent makes a unary claim). Routes by `claim-link-class`.
- a link class's `MAKE-<name>` is wrapped as the arity constructors
  are (identity check, extent and stamp encoding, standing check);
  it takes `:subject-node` / `:object-node`, never `:from` / `:to`.
- condition `unresolved-link-endpoint` (`:role`, `:namespace`,
  `:key`, `:reason` `:none` or `:ambiguous`).

- [ ] **Step 1: failing tests:** `make-claim` of a link relation
  makes one edge from the subject's node to the object's; of another
  relation a vertex; `link-claim-in-its-own-transaction`; a given
  node that is not the named end signals `endpoint-mismatch`; a
  missing end and an ambiguous end signal `unresolved-link-endpoint`
  and write nothing; an end in another store is accepted when its
  node is passed; `claim-identity-key` of the edge equals the key of
  the same claim made as a binary vertex in an old-form family
  (same producer, ends, relation).
- [ ] **Step 2-4:** fail, implement (endpoint lookup reuses
  `%same-store-candidates`), pass. Commit.

### Task 6: readers and validators take either kind

**Files:** `spacetime/claim-query.lisp`, `functors.lisp`, `link.lisp`,
`membership.lisp`, `temporal.lisp`, `register.lisp`.

**Interfaces — produces:**
- `(map-claims fn graph family &key collect-p)`: every claim of the
  family in GRAPH, vertex claims then link claims, read past the
  walk's test; with COLLECT-P the nodes are materialised and
  returned as a list.
- `(claim-family-in-store-p family graph)`: the family's unary class
  is a vertex type of GRAPH.
- `(%claim-by-id graph id)`: the claim with ID, vertex or edge.

- [ ] **Step 1: failing tests**, each with a vertex claim, a link
  claim, and both under one key: `claims-touching` in each role,
  with and without `:relation`; `claims-by-producer`,
  `claims-by-relation`, `claims-touched-after`,
  `delete-claims-by-producer`; `claim-namespaces`,
  `claim-relations`, `claim-keys` in each role; `:as-of` and
  `:as-of-epoch` on a link claim; `claim-endpoint`,
  `claim-endpoints`, `node-claims` (each role, `:current` on and
  off); `related/3` and `claimed/4`; `retract-claim` and
  `reopen-claim`; the membership validator and its audit; the
  temporal validator and its audit with a vertex and a link claim of
  one base tuple; `link-claim-endpoints` skips link claims;
  `claim-lookup-by-id-takes-either-kind`.
- [ ] **Step 2-4:** fail; implement per spec §5.5's table, replacing
  each arity test and object-side read on `claim-family-binary` with
  `claim-family-object`; pass; the spacetime suite whole. Commit.

### Task 7: what a walk sees, and the delete guard

**Files:** `spacetime/claim-link.lisp`, `claim.lisp` (the method is
emitted per family on its link class).

**Interfaces — produces:**
- `(claim-holds-p claim &optional instant)`: current, a presence
  standing, validity covering INSTANT (now by default).
- `*claim-walk-instant*`: NIL for now, else the instant a walk
  tests.
- `active-edge-p` method on each family's link class.
- condition `endpoint-has-link-claims` (`:node`, `:claim`), from a
  commit validator on a vertex delete.

- [ ] **Step 1: failing tests:** `outgoing-edges`, `map-edges`,
  `traverse`, `reachable/3` and the generated functor each yield a
  holding link and none of: a retracted one, one of absence
  standing, one whose validity ended, one whose validity starts
  later; `walk-yields-the-period-that-holds`; with
  `*claim-walk-instant*` bound inside the ended period it is
  yielded; `node-claims` without `:current` and `map-claims` still
  return all; `retracted-link-survives-reopen` (found by
  `claims-touching`, counted not current, after a rebuild and a
  reopen); `compact-edges` leaves a retracted link claim; deleting a
  vertex with a current link claim, and with only a retracted one,
  is refused, and a vertex with none is deleted.
- [ ] **Step 2-4:** fail, implement, pass; spacetime suite. Commit.

### Task 8: the rules layer

**Files:** `rules/facts.lisp`, `run.lisp`, `compile.lisp`,
`delta.lisp`, `standing.lisp`; `tests/rules/suite.lisp` (fixture
family `rtl` with `:links t`, source `rtl-thing`, link relations
`knows` and `owns`); create `tests/rules/link-tests.lisp`.

- [ ] **Step 1: failing tests:** `claim/7` over a link claim by each
  route of spec §5.5 (bound claim, subject with relation, subject,
  object, subject namespace, object namespace, the family walk);
  `claim-after/9` bounds hold for link claims; `claim-absent/7`;
  `claim-current-valid/10` gives the fused answer row for row with a
  link claim among vertex claims; `claim-touched-after/4`; a rule
  whose head is a link relation writes an edge, keeps it on a rerun,
  sweeps it when its premise goes; a head whose end has no node is a
  refusal under tag `:link-endpoint`; `premises-of` and
  `dependents-of` resolve a link premise; forward evaluation: a
  commit of a link claim reaches a standing rule's delta and a
  production fires on it; a rule is refused for a store that lacks
  the family and runs for one that has it in the new form; every
  link functor has a standing-query class; the suite's two lookup
  counts are unchanged for the old-form fixtures.
- [ ] **Step 2-4:** fail; implement (`claim-family-object` for arity
  and object reads; `map-claims` for the two scans; `make-claim`
  for the constructor; `claim-family-in-store-p` for the store
  check); pass; the rules suite whole and the spacetime suite.
  Commit.

### Task 9: a family that adopts the form with claims stored

**Files:** create `tests/spacetime/adopt-links.sh` and its two Lisp
files under `tests/spacetime/adopt/`; `tests/README.md`; CI's list
if scripts are listed there.

- [ ] **Step 1:** image one writes a store with an old-form family:
  things, a unary claim, binary claims between things and to a
  value. Image two declares the family with `:links t` and a link
  relation the store does not hold, opens the store, and asserts:
  the open succeeds; old claims are found by subject, by object, by
  producer, in the vocabulary and the counts; a link claim is
  written and found; a link relation declared over a relation the
  store holds is refused at its first edge; an edge made below the
  constructor with an old claim's identity is refused.
- [ ] **Step 2:** watch it fail where the object-side specs are
  empty; fix what remains in `%ensure-*-built` so a spec whose owner
  changed is built at open; pass. Commit.

### Task 10: the third way, and the "after"

- [ ] **Step 1:** add the `edges` way to `bench-claim-edges` (family
  `ce-fact` with `:links t`, the three relations as link classes;
  hop cases through `outgoing-edges` typed by the relation's class).
- [ ] **Step 2:** three runs by turns with the before's commit
  rebuilt for comparison on the same night; commit the third after
  report; the entry in `docs/perf-baselines.md` gives all three ways
  on every case.
- [ ] **Step 3:** for each case where `edges` is slower than either
  other way, file an engine issue with the figures (spec §1, §6).
  Commit.

### Task 11: docs, coverage, handoff

- [ ] The claim model figure and text in `docs/architecture.md`
  (the `diagrams` skill); the manual's claim chapter;
  `docs/codebase-notes.md` and the test that keeps its names true;
  `docs/rules.md`; `examples/example-spacetime.lisp` and
  `tests/load-examples.sh`; `CHANGELOG.md` under Unreleased.
- [ ] `tests/coverage.sh` for the spacetime and rules systems, then
  `tests/coverage-report.py changed DIR experiment`: each listed
  line gets a test or a reason in the handoff.
- [ ] Whole-branch review by a fresh reviewer; fix what it finds.
- [ ] `Ready for review:` on #630 with the one command, what was not
  done, and that ECL was skipped. Commit.
