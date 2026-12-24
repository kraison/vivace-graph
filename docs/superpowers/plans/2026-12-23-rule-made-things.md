# Rule-Made Things Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** A rule's head can spell the key of a thing with `thing-key`,
and the engine makes that thing's node in the rule's own write (#649).

**Architecture:** A new file `rules/things.lisp` holds the key's
spelling, the makers and the per-transaction memory of things found or
made. The guard admits `thing-key` in rule text, the compiler turns it
into a `thing-key-term` in the head, and both places that construct a
conclusion go through one new function that gets the thing first.

**Tech Stack:** Common Lisp (SBCL), FiveAM, `graph-db/rules`.

**Spec:** `docs/superpowers/specs/2026-12-23-rule-made-things-design.md`

**Method:** natively in one session, one fresh whole-branch review at
the end. The tasks share the run's transaction, so they are not split
between workers.

## Global Constraints

- Lisp: spaces only, 80 columns at most, terse comments that point at
  the spec or #649.
- No host names; this repository is public. Domain-neutral wording.
- `thing-key` stands only at a head's subject key or object key.
- Joined by `/`; in every part but the last `%` is `%25` and `/` is
  `%2F`; the last part is as it is.
- Refusal tags: `:thing-maker` for a maker that is missing, signals or
  answers wrongly; `:rule` for a bad part or an empty key.
- Three tries at most when another writer makes the same thing first.
- A rule never deletes a node. Rules without `thing-key` behave and
  cost as they do now.
- Suites run from the worktree (`tests/rules/run-test.sh`,
  `tests/run-suite.sh`), never two builds of one tree at once.

## Review Focus

1. A thing's own key holding `/` or `%`, in any part: no two things
   share a key, and a lost premise still finds its conclusion (Task 2).
2. A transaction that is tried again: no node from the lost attempt is
   used, and the count is of the attempt that stood (Tasks 3 and 4).
3. A rule rewritten from a plain key to `thing-key`, or to another
   number of parts: old conclusions are retracted, not left (Task 5).
4. A namespace with two source classes, or a thing that was deleted:
   the lookup must not make a second live one or use the dead one
   (Task 3).
5. A run inside its caller's own transaction: the thing made there is
   found by the next run in it (Task 5).

---

### Task 1: The key's spelling

**Files:** Create `rules/things.lisp` and `tests/rules/things-tests.lisp`;
modify `graph-db.asd` (after `package`; the test file after `link-tests`).

**Interfaces:** Produces `(%join-thing-key parts)` => string, PARTS
strings; `(%split-thing-key key count)` => COUNT strings, or NIL when
KEY has fewer parts; `(defstruct thing-key-term parts)`.

- [ ] **Step 1: failing tests.** `thing-key-joins-with-slashes`:
  `("disk-full" "m-17")` => `disk-full/m-17`; `("a/b" "c")` =>
  `a%2Fb/c`; `("a" "b/c")` => `a/b/c`; `("50%" "x")` => `50%25/x`;
  `("x%2Fy")` => `x%2Fy`. `thing-key-splits-back`: for every pair and
  triple over `"" "a" "/" "%" "%2F" "a/b" "%25"`, splitting the join
  gives the parts, and no two lists of one length join alike.
  `(%split-thing-key "a" 2)` => NIL.
- [ ] **Step 2:** `tests/rules/run-test.sh thing-key-joins-with-slashes`:
  fails, undefined function.
- [ ] **Step 3:** write both functions. Step 4: both tests pass. Commit.

### Task 2: `thing-key` in a rule's head

**Files:** Modify `query/guard.lisp` (`*prolog-rule-only-terms*`,
`%guard-goal`), `query/package.lisp`, `rules/compile.lisp`
(`%head-goal-count` binds `*guarding-rule-text*`; `%head-key`,
`%parse-head`, `compile-rule`), `rules/run.lisp` (`%term-value`,
`%head-goals`). Test: `tests/rules/things-tests.lisp`.

**Interfaces:** Consumes Task 1. Produces a head whose `head-skey` or
`head-okey` may be a `thing-key-term`; `(%term-variables term)` => the
variables of a head term; `(compiled-rule-makes compiled)` => true when
the head holds a `thing-key-term`.

- [ ] **Step 1: failing tests,** on a store where the things are there:
  - a stored rule, a `def-rule` in Lisp forms and a `make-rule-spec`,
    each with `(thing-key "full" ?s)`, conclude about `full/a`;
  - an integer part is written decimal;
  - refused at compile, naming the reason: `thing-key` in the body, as
    the head's namespace, with no part, with a variable the body does
    not bind, with a premise's `?c`, nested, and in a rule that reads
    its own conclusions, alone or through a second rule;
  - `thing-key` in a one-off query is refused by the guard as today;
  - a lost premise retracts one conclusion of two by the `:targeted`
    path, with keys that hold `/`, and `rule-report-inferences` stays
    the same when the store holds ten times the facts.
- [ ] **Step 2:** run them, see each fail. **Step 3:** implement; a key
  that does not split, or whose literal parts differ, gives a goal that
  fails. **Step 4:** they pass, and `run-test.sh rules-suite`. Commit.

### Task 3: The maker, and making in the run's write

**Files:** Modify `rules/things.lisp`, `rules/package.lisp`,
`rules/run.lisp` (`%reconcile-claims`, `%round-delta`, the report, every
reset of `derived`). Test: `tests/rules/things-tests.lisp`.

**Interfaces:** Produces, exported: `(register-thing-maker namespace
function)`, `(unregister-thing-maker namespace)`, `(thing-maker
namespace)`, `(rule-report-made report)`. FUNCTION takes `(graph
namespace key)`, runs with `graph-db:*graph*` bound to GRAPH, and
returns the node. Internal: `(%construct-claim compiled graph report
args)`, the one constructor of a conclusion; `(%thing-for graph report
namespace key)` => node.

- [ ] **Step 1: failing tests:** a link, a property and a unary
  conclusion each make the missing thing, as subject and as object, with
  the claim's edge to it; a second run makes nothing and calls no maker;
  two conclusions of one run about one thing call it once; an existing
  thing is used; a deleted one is not; a plain end with no node is
  refused as before; each `:thing-maker` row of the spec's section 4,
  with nothing written; an empty key is `:rule`; `made` counts.
- [ ] **Step 2:** see them fail. **Step 3:** implement. The memory of
  things is new at each attempt of a transaction. **Step 4:** they pass,
  and the rules suite. Commit.

### Task 4: Two writers, one thing

**Files:** Modify `rules/run.lisp` (every write transaction of a run
goes through `%call-writing-conclusions`), `rules/things.lisp`. Test:
`tests/rules/things-tests.lisp`.

**Interfaces:** Produces `(%call-writing-conclusions graph thunk)`,
THUNK's values from one transaction, tried again while its commit fails
on a unique key this attempt made, `+thing-tries+` = 3 in all.

- [ ] **Step 1: failing tests:** a maker that, on its first call, has a
  second thread commit the same thing: the run ends `:derived`, one
  live thing, the claim linked to it, `made` 0. The same in a forward
  step. A rival at every call: `:refused` after three calls. A unique
  violation of another class is refused at once, as today.
- [ ] **Step 2-4:** as above. Commit.

### Task 5: Every way in

**Files:** Test: `tests/rules/things-tests.lisp`. Code only where a test
fails.

- [ ] One test each: `run-rules`; a forward step that gains a premise;
  one that loses it (the claim ends, the thing stays) and gains it again
  (the same node); a merging rule; a `:stated` rule, plain and
  `:history`; a rule that shares a recursive stratum without reading it;
  a cross-store scope; a run inside its caller's transaction; a retired
  rule; a rule rewritten from a plain key; a store closed and opened.
  Forward and full runs over one set of facts leave the same things.
- [ ] Remove each of the two calls of `%construct-claim`'s thing step in
  turn and see a test fail. Commit.

### Task 6: Cost, documents, review

- [ ] Bench `bench-rule-made-things` in `tests/perf/rules-bench.lisp`:
  a full run and forward steps making N things, against the same
  conclusions over things already there. Existing rules benches at the
  branch's base and head by turns, five rounds.
- [ ] `docs/rules.md` ("Things a rule makes", the refusal tags, the
  report), the manual's rules part if it lists them, `CHANGELOG.md`,
  `docs/perf-baselines.md`, `docs/architecture.md` where it counts files.
- [ ] Coverage of the changed lines; the rules, query, spacetime and
  main suites; `tests/check-build-warnings.sh`.
- [ ] Whole-branch review by a fresh reader; fixes test-first.
