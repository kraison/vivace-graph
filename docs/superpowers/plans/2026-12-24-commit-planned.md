# Application code runs before a commit takes effect: implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** approved by Kevin on 2026-12-24, without Task 7, and built on
the same day; how it came out differs in places, and `docs/commit-steps.md`
describes the code. Task 7 is
tied to the log file of each commit, which one log for the whole store may
replace (#10051). Two things of it the other tasks need: the lists of steps
in the tests follow the code as each task changes it, and in Task 5
`commit-kill.sh` fails a round whose total is wrong (#10039).

**On `experiment`** the same work is a series of its own, without the
port's files. The commits, `windows-port`, `tests/windows-suites.txt` and
`docs/windows.md` named here are the port's.

**Goal:** Every view, index, count and geometry function runs before a
transaction's log file has its name, so that one that fails refuses the
commit and changes nothing, and one that never returns can be ended by a
time limit (GH #10043). It fixes #10039, #10040, #10053 and #10054 on the
way, and #10055 for commits.

**Architecture:** After validation, `%commit` makes a write plan: the new
heads, and for each view and index the steps that store it. The apply then
only carries the steps out. The functions that work out index keys today
are kept: while a plan is made, what they would store is recorded instead,
as the count indexes do already (#521). Views get a new planner, because
their totals depend on their rows.

**Tech stack:** Common Lisp (SBCL; CCL and ECL on Linux), FiveAM, Bash.

**Spec:** `docs/superpowers/specs/2026-12-24-atomic-commit-design.md`,
sections 4, 10 and 13 (part 3).

## What was measured first (Linux, SBCL, 2026-12-24)

An error in each application function in turn, during a commit that
creates, updates or deletes one node:

| The function | Calls in a create, an update, a delete | What an error leaves today |
|---|---|---|
| a view's map | 1, 2, 1 | part of the commit, every time |
| a view's reduce | 1, 2, 1 | part, every time |
| an ordered index's `:canonicalize` | 1, 2, 2 | part, every time |
| a unique index's `:canonicalize` | 2, 3, 2 | part, but for the first call of a create and an update, which is the check |
| `node-geometry` | 1, 2, 1 | part, every time |
| a count's `:canonicalize` | 1, 4, 1 | nothing at once; the next open applies the transaction |

- A count's `:current-p` was not tried; it is called in the same place.
- A map function that makes a node: the node is lost, and the commit
  reports success. One that sets a slot of its node leaves the node saying
  4 and the view 44 after an open (#10053).
- A map function that reads a view of its own type waits for itself, and
  every commit after it waits too (#10055).
- A node changed and then deleted in one transaction stays in a view's
  total: 6 where 4 is right (#10054). A key yielded twice for each of four
  nodes counts 8, not 4.
- Text of 9,000 characters as a view's key on a B+ tree: an error after
  the node is stored. 2,500 characters worked, with small neighbours.
- How a full B+ tree page is split, simulated with entries of up to half a
  page: the present rule failed 23,000 times in 800,000 inserts, the
  nearest split where both halves fit never.
- All 361 pairs of the 19 kinds of key have an order. A key of any other
  kind signals as soon as it is compared with itself: 0.2 µs, against 35 µs
  for a search in a view of 10,000 rows. A vector does not show what is
  inside it this way, so the check goes into lists and vectors.

## Choices to check

1. **A function that writes refuses the commit** (#10053). Today it
   reports success and loses the write.
2. **A B+ tree takes a key and value of up to 2,028 bytes.** Up to there
   an entry always fits. Today up to about 4,000 bytes work when the
   neighbours are small, and signal after the commit has taken effect when
   they are not. A node stored earlier with a longer key can be deleted or
   given a shorter one, but not saved with the long one. The B+ tree is
   used only where a graph asks for it; the skip list has no such limit.
3. **A key is compared with itself, not searched for in its index**, as
   the design has it. It finds the same faults, and costs less.
4. **Opens, slaves, restores and pulls keep running these functions while
   they write**, with the same code for the totals, so #10039 is fixed for
   them here. Planning them before they change anything is #10046, with
   the overlay that works from a list of writes.
5. **A peer's own records of a commit stay where they are** until #10044.
   The design has them in the plan, but they run no application code, and
   the other session's change to them (#10041) lands first.
6. **The speed limit in Task 8 is my proposal:** one indexed node at most
   5% slower, larger commits no slower.

## Global constraints

- Lisp: spaces only, 80 columns at most, terse comments that point at the
  spec or an issue.
- Public repository: no host names, and no private project is named.
- The engine's file formats do not change.
- An existing test is never changed to pass. The lists of steps in
  `tests/commit-steps-tests.lisp` follow the code, and a step may leave
  the list of broken ones, never join it.
- An application function runs no more often than now.
- `%uix-claim`, `%uix-release`, `apply-tx-writes-to-views` and
  `apply-tx-writes-to-count-indexes` keep their arguments and do their
  work at once when no plan is being made: tests and the pulls call them.
- On the Windows laptop the suites run one at a time.
- Built on a branch of `windows-port`, merged into it locally at the end.
  Nothing is pushed without Kevin's word.

## Review focus

1. A node created, changed and deleted in one transaction, or changed and
   then deleted: its rows, keys and totals are those of the last state, and
   none of the old node's rows stays (Task 5).
2. A view function that never returns: a time limit ends it, nothing has
   changed, and the next commit goes ahead (Task 5).
3. A view dropped by another thread between the plan and the writing: the
   commit stands and leaves nothing of the view (Task 5).
4. A transaction of 10,000 nodes: its time and memory are no worse than
   now (Tasks 1 and 8).
5. A copy whose commit was refused, saved again in a new transaction: it
   commits, with the right revision (Task 3).

## Files

- Create `write-plan.lisp` (after `count-journal` in `graph-db.asd`): the
  plan, how it is made, checked and taken back.
- `utilities.lisp`: recording steps; the check of a key's order.
- `bplus-tree.lisp`, `skip-list.lisp`, `mem-skip-list.lisp`: the check of
  an entry; the B+ tree's split.
- `unique-constraint.lisp`, `index.lisp`, `count-journal.lisp`,
  `views.lisp`, `transactions.lisp`, `conditions.lisp`, `package.lisp`.
- Create `tests/commit-plan-tests.lisp`; change
  `tests/commit-steps-tests.lisp`, `tests/commit-kill.lisp`,
  `tests/commit-kill.sh`, `tests/perf/benchmarks.lisp`,
  `tests/windows-suites.txt`.

---

### Task 1: An error in each function, and the speed before

**Files:** create `tests/commit-plan-tests.lisp` (`commit-plan-suite`, in
`graph-db-suite`); `graph-db.asd`; `tests/windows-suites.txt`;
`tests/perf/benchmarks.lisp`

**Produces:**
- `(%cp-broken &key (role :commit) (backend :skip-list))` => the places
  `(FUNCTION WRITE CALL)` where an error does not leave the store as it
  was, at once and after a close and an open. FUNCTION is `:map`,
  `:reduce`, `:index`, `:unique`, `:count`, `:current-p` or `:geometry`,
  WRITE `:create`, `:update` or `:delete`; ROLE is `:commit`, `:memory` or
  `:peer`. It counts the calls itself, so none is left out.
- `(%cp-state g)`, what every way to read gives, as `%cs-state`.
- `*cp-broken*`, the FUNCTIONs that are still broken: all of them.
- The benchmark label `commit-10000-indexed`: two transactions of 10,000
  creates.

- [x] **Step 1:** Write the helpers and the test. The engine does not
  change:

```lisp
(test an-error-in-application-code-still-breaks-these
  "GH #10043.  One that is mended fails here until it is off the list."
  (dolist (role '(:commit :memory :peer))
    (is (equal *cp-broken*
               (remove-duplicates (mapcar #'first (%cp-broken :role role))))
        "~A" role)))
```

- [x] **Step 2:** Run `commit-plan-suite`. Expected: ok with all seven on
  the list. Take one off and run again. Expected: FAILED; put it back.
- [x] **Step 3:** Run `bench-commit-steps` three times on Windows and on
  Linux. Keep the reports as
  `results/commit-plan-before-<label>-<sha>-r<n>.report`.
- [x] **Step 4:** Commit: `tests: an error in each application function of
  a commit, and the speed before (GH #10043)`.

### Task 2: An entry of up to half a page always fits a B+ tree

**Files:** `bplus-tree.lisp`, `tests/bplus-tree-tests.lisp`

**Produces:** `(bpt-entry-limit tree)` => 2,040 for a page of 4,096: half
of what a page holds. An entry of KLEN and VLEN octets is within it when
the larger of KLEN + VLEN + 6 (in a leaf) and KLEN + 12 (as a separator)
is no larger.

Why half: a page that overflows held everything but the new entry, so what
is before it and what is after it are together at most one page. The
smaller of the two is at most half, and takes the new entry.

- [x] **Step 1:** Write the tests:

```lisp
(test entries-of-up-to-half-a-page-always-fit
  "3,000 entries of 1 to the limit, in random order, 20 seeds: no insert
signals, and every key is found and in order.")
(test a-half-page-entry-fits-beside-larger-ones
  "The same into a tree that already holds entries of nearly a page.")
```

- [x] **Step 2:** Run. Expected: FAILED, "entries too large for two
  4096-byte pages": the split goes by half the bytes, which can put too
  much on the left.
- [x] **Step 3:** `%bpt-split-index` keeps its choice when both sides fit,
  and otherwise takes the split nearest to it where both do.
- [x] **Step 4:** Run the suite and `bplus-recovery-suite`. Expected: ok.
- [x] **Step 5:** Commit: `bplus-tree: a split finds the place where both
  halves fit (GH #10043)`.

### Task 3: The plan, with ordered and unique indexes

**Files:** `utilities.lisp`, `write-plan.lisp`, `skip-list.lisp`,
`mem-skip-list.lisp`, `bplus-tree.lisp`, `unique-constraint.lisp`,
`index.lisp`, `transactions.lisp`, `conditions.lisp`, `package.lisp`

**Produces:**
- `(planned-steps &body body)`, macro: BODY with each `plan-or-do` in it
  recorded; => the steps in order, each `(NAME . ARGUMENTS)`.
- `(plan-or-do name &rest arguments)`: record the call, or make it when no
  plan is being made. `(store-planned-steps steps)` makes them.
- `(check-key-order key)`: signals when a part of KEY, inside lists and
  vectors too, has no order or is not equal to itself (a NaN).
- `(check-index-entry map key value place)`, generic: a skip list checks
  the order and that both serialize; a memory skip list the order; a B+
  tree also `bpt-entry-limit`. PLACE names the view or index in the
  message.
- `index-entry-error`, exported, with readers `index-entry-error-key`,
  `-place` and `-reason`: `:no-order`, `:not-storable` or `:too-large`.
- `(plan-writes tx graph)` => a `write-plan` with slots `heads`, `unique`,
  `secondary`, and from later tasks `spatial`, `counts`, `views`;
  `(withdraw-plan plan)` puts the heads back.
- Slot `write-plan` of `tx`; `(write-plan-of transaction)` is NIL for
  every other kind.

- [x] **Step 1:** Write the tests, each for `:commit` and `:memory`:

```lisp
(test a-key-with-no-order-refuses-the-commit
  "A canonicalizer gives a hash table, alone and inside a list: reason
:no-order, and the state before.")
(test a-key-too-long-for-a-b+-tree-refuses-the-commit)  ; on disk only
(test a-refused-copy-can-be-saved-again
  "Refused in the plan; its revision is then one more than the committed
one's.")
(test a-refusal-in-the-plan-leaves-the-store-working
  "The next commit, a close and an open, and a replay of its log file.")
(test a-commit-stores-what-its-replay-stores
  "300 random transactions, one id written twice in some, on each index
backend: the store a commit made and one that replayed the same log files
read the same.")
```

- [x] **Step 2:** Run. Expected: FAILED, all but the last, which guards
  what must not change.
- [x] **Step 3:** In `%commit`, once the validators are done: draw the id,
  make the plan with `*graph*` and `*commit-epoch*` bound as in the apply
  and `*read-own-writes*` true, then grow the vector segments. The heads
  get their revision and commit number first, since application code may
  read them. A plan whose commit does not get its name is withdrawn. A
  refusal may leave a gap in the ids, as a refused rename does today, and
  an empty index that its transaction would have been the first to use.
- [x] **Step 4:** `%uix-claim`, `%uix-release`, `%ix-claim`, `%ix-release`
  call `uix-put`, `uix-remove`, `ix-put`, `ix-remove` and
  `set-node-origin` through `plan-or-do`, and check an entry while a plan
  is made. `apply-transaction` stores the planned steps in the place of
  each pass, and runs the pass as now without a plan.
- [x] **Step 5:** Take `:index` and `:unique` off `*cp-broken*`. Run the
  suite, `index-suite`, `unique-constraint-suite`,
  `unique-constraint-paths-suite`, `key-order-suite`, the peer suites.
  Expected: ok.
- [x] **Step 6:** Commit: `transactions: plan ordered and unique indexes
  before a commit takes effect (GH #10043)`.

### Task 4: Spatial indexes and counts

**Files:** `transactions.lisp`, `spatial-index.lisp`, `count-journal.lisp`,
`write-plan.lisp`

**Produces:**
- `(%store-spatial-entry graph index id geometry cells tag place)` and
  `(%drop-spatial-entry …)`, the parts of `%spatial-index-node` and
  `%spatial-unindex-node` after the geometry is known, with the warning
  about precision. `spatial-index-insert` and `-remove` take `:cells`.
- `(plan-count-writes writes graph)` => what `%count-plan` gives, for a
  graph with or without a count journal.

- [x] **Step 1:** Write the tests:

```lisp
(test the-coarsening-warning-comes-after-the-commit)
(test a-count-on-a-memory-or-peer-graph-is-planned
  "Its canonicalizer runs before the commit takes effect.")
```

- [x] **Step 2:** Run. Expected: the second FAILED for `:memory` and
  `:peer`.
- [x] **Step 3:** `node-geometries` and the cells are worked out in the
  plan, the entries are stored in the apply. `%count-plan` files its
  changes by index and not by address, which a memory graph's has none of.
  `prepare-count-pass` records the plan it is given in the journal; it no
  longer makes one for a commit.
- [x] **Step 4:** Take `:geometry`, `:count` and `:current-p` off the list.
  Run the suite, the spatial and the count suites, and
  `tests/count-journal-kill.sh`. Expected: ok.
- [x] **Step 5:** Commit: `transactions: plan spatial entries and counts
  before a commit takes effect (GH #10043)`.

### Task 5: Views and their totals

**Files:** `views.lisp`, `transactions.lisp`, `write-plan.lisp`

**Produces:**
- `(plan-view-writes writes graph)` => a list of `view-plan`, each a view
  and its steps in order: rows out, rows in, key totals, the total over
  all keys.
- `(store-view-plans plans graph)`: takes each group's write lock once,
  and passes by a view that is no longer the one that was planned.
- `apply-tx-writes-to-views` is the two back to back. `add-to-view` stays
  for a rebuild; `remove-from-views` makes and stores a plan of rows out.

How a total is worked out, since the tests leave it open:

```text
rows: a table (key, id) -> value or gone, filled write by write;
      a row that a node already has under a key counts once
for each key with a changed row
  if a row went out, or a row to put in is already stored
       total = reduce over all rows of the key as they will be
  else total = reduce (old total, value) for each new row, as now
for the total over all keys
  if any key was reduced anew: reduce over all key totals as they will be
  else as above.  No rows: no total.
```

A row that is already stored means that a killed commit may have counted
it. Rows are stored before totals, so a total never counts a row that is
missing (#10039).

- [x] **Step 1:** Write the tests, for `:lessp` and `:greaterp` views:

```lisp
(test a-replay-counts-a-transaction-once)          ; GH #10039
(test a-view-with-no-rows-has-no-total)            ; GH #10040
(test a-key-yielded-twice-for-a-node-counts-once)
(test totals-equal-a-rebuilds
  "After each of 300 random transactions, with a node created, changed and
deleted, and one changed and then deleted, among them.")
(test a-node-changed-and-deleted-at-once-leaves-no-row)    ; GH #10054
(test a-view-function-that-never-returns-ends-by-a-time-limit) ; not CCL
(test a-view-function-may-read-any-view            ; GH #10055
  "Of its own type and of another: as they are without its transaction.")
(test a-view-function-sees-its-transactions-nodes-and-edges)
(test a-view-dropped-after-the-plan-is-passed-by)
```

  The function that never returns gives up after 10 seconds, and each
  commit that may hang runs in a thread that is waited for no longer than
  that, so that a red run ends.
- [x] **Step 2:** Run. Expected: FAILED, all but
  `a-view-function-sees-its-transactions-nodes-and-edges`, which guards
  what must not change.
- [x] **Step 3:** Write the planner. No view lock is held while a map or
  reduce function runs: rows are read under the read lock first. A deleted
  node's rows out come from the old node, not from the changed copy.
- [x] **Step 4:** Take `:map` and `:reduce` off the list, which is then
  empty: the test becomes `an-error-in-application-code-changes-nothing`.
  Run the suite, `view-suite`, `view-walk-suite`, `view-lock-suite`,
  `view-stress-suite`, `peer-index-suite`, `memory-graph-suite` and the
  acid system. Expected: ok.
- [x] **Step 5:** Commit: `views: plan rows and totals before a commit
  takes effect (GH #10043, #10039, #10040, #10054, #10055)`.

### Task 6: A function that writes refuses the commit

**Files:** `write-plan.lisp`, `transactions.lisp`, `conditions.lisp`,
`package.lisp`

**Produces:** `(check-only-read tx logged)`: signals
`write-during-commit-error` (exported) when TX's writes are not the ones in
LOGGED, the list that went into the log file, or when a node of one, new or
old, was changed since.

- [x] **Step 1:** Write the tests, for a map function, a canonicalizer, a
  `:current-p`, a `node-geometry` method and a commit validator:

```lisp
(test a-function-that-makes-a-node-refuses-the-commit)      ; GH #10053
(test a-function-that-sets-a-slot-refuses-the-commit
  "The node reads as before, at once and after an open.")
(test a-function-that-saves-or-deletes-refuses-the-commit)
```

- [x] **Step 2:** Run. Expected: FAILED: each commit reports success.
- [x] **Step 3:** `%commit` keeps the list that `prepare-tx-persistence`
  wrote, and checks it when the plan is made.
- [x] **Step 4:** Run the suite, and the spacetime and rules systems, whose
  validators and hooks run around a commit. Expected: ok.
- [x] **Step 5:** Commit: `transactions: refuse a commit whose functions
  write (GH #10053)`.

### Task 7: Old versions after the mark; the steps and the kills

**Left out,** see the status above. Kept for the work on #10051.

**Files:** `transactions.lisp`, `tests/commit-steps-tests.lisp`,
`tests/commit-kill.lisp`, `tests/commit-kill.sh`

**Produces:** `*cs-plan-steps*`, the steps before the log file has its
name, where an error, a limit, a warning and a kill leave the state before;
`*cs-steps*`, the writing: counts recorded, nodes, `store-view-plans`,
`store-planned-steps`, vectors, counts set, the id file, the mark, the old
versions.

- [ ] **Step 1:** Change the lists, and write the tests:

```lisp
(test an-error-in-the-plan-changes-nothing
  (is (null (%cs-broken :error :steps *cs-plan-steps*))))
(test a-failed-removal-of-old-versions-leaves-the-commit
  "It is logged; the next change of the node removes them.")
```

- [ ] **Step 2:** Run. Expected: the second FAILED: the error reaches the
  caller.
- [ ] **Step 3:** Move `reap-old-versions` out of `apply-transaction`:
  `%commit` and `apply-transaction-file` call it after the mark, still
  under the manager lock, and log a failure. A snapshot's restore only
  creates, and a pull has its own call.
- [ ] **Step 4:** `commit-kill.sh` also stops before each plan step, and a
  wrong total fails a round. Run it on Windows and Linux. Expected: every
  round ok.
- [ ] **Step 5:** Commit: `transactions: remove old versions once the
  commit is marked (GH #10043)`.

### Task 8: Docs, speed after, and the checks

- [x] **Step 1:** `docs/commit-steps.md`: step 4 as built, and what
  application code still runs in step 8 and for whom. The manual, chapters
  5, 8 and 13: an error in these functions refuses the commit; they must
  only read; a view's function sees its transaction's nodes but every view
  without it, and during a rebuild must not read a view of its own type
  (#10055 stays open for that); the B+ tree's limit. Also
  `docs/architecture.md`, the README if it names the limit, CHANGELOG, and
  the design's section 4: how order is checked, and choices 4 and 5.
- [x] **Step 2:** The benchmark, before and after in turn, three rounds on
  each system. Expected: `commit-1-indexed` at most 5% slower,
  `commit-100-indexed` and `commit-10000-indexed` no slower. Otherwise
  find out why before going on. Numbers into `docs/perf-baselines.md`.
- [x] **Step 3:** Coverage of the changed lines: each has a test or a
  reason. Each new rule is taken out in turn, and a test must fail.
- [x] **Step 4:** All suites on Windows and Linux, the separate systems,
  the kill scripts, the build warnings; the two commit suites on CCL and
  ECL. Expected: ok.
- [x] **Step 5:** A fresh reviewer reads the branch. Fix what it finds in
  one pass, with a failing test first.
- [x] **Step 6:** Merge into `windows-port` locally. Update #10043, #10039,
  #10040, #10053 to #10055, #657 and #10029, and hand over with what is
  left: an error inside the engine's own writing still leaves part of a
  commit until #10045.
