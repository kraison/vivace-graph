# A time limit cannot cut a commit: implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [x]`) syntax for tracking.

**Status:** built on 2026-12-24; approved by Kevin the same day, to be built in one session
with one fresh review at the end.

**On `experiment`** the same work is a series of its own, without the
port's files. The commits, `windows-port`, `tests/windows-suites.txt` and
`docs/windows.md` named here are the port's.

**Goal:** Once a transaction's log file has its name, no time limit, ended
thread or warning stops its commit part way, and an older log file is
settled before a newer commit is written (GH #10029, parts 1 and 2).

**Architecture:** One macro holds off interrupts on every Lisp. `%commit`
is inside it from the rename to the mark, and so are the replay, a slave's
apply and a device's pull. Warnings raised meanwhile are kept on the
transaction and issued after the hooks. The tests put a fault before each
step by swapping the step's function, so the engine gets no test code.

**Tech stack:** Common Lisp (SBCL; CCL and ECL on Linux), FiveAM, Bash.

**Spec:** `docs/superpowers/specs/2026-12-24-atomic-commit-design.md`,
sections 3, 6, 9, 10 and 13 (parts 1 and 2).

## What was measured first (Linux, SBCL, 2026-12-24)

One transaction with a create, an update, a delete and an edge, on a type
with a view and its total, an index, a unique slot, a geometry, a vector
and a count index. A fault before each of 25 steps in a new store; then
every way to read is compared, at once and after a close and an open.

| fault | the code now | held off |
|---|---|---|
| a time limit | 24 of 25 steps leave part, or bring it back later | **0** |
| a warning whose handler leaves | 25 of 25 | (Task 4) |
| an error | 24 of 25 | no help: parts 3 to 5 |

- The 25th step is the mark. A time limit there is taken for a failed
  mark, and lost.
- From step 21 on the store is right at once, and its view totals are
  wrong after the open: #10039.
- Passing a transaction to the slaves puts it in a mailbox. It does not
  wait for the network, so it may be held off too.

## Global constraints

- Lisp: spaces only, 80 columns at most, terse comments that point at the
  spec or an issue.
- Public repository: no host names, and no private project is named.
- The engine's file formats do not change.
- An existing test is never changed to pass.
- On the Windows laptop the suites run one at a time.
- Built on `atomic-commit-10029`, merged into `windows-port` at the end.
  Nothing is pushed without Kevin's word.

## What gets worse until the next parts

The application's own code still runs in step 8, and views' locks are
taken there. Held off, a view's function that never returns, or a reader
that keeps a view's lock and waits for this commit, can no longer be
ended by a time limit. Part 3 moves the code out and part 4 the locks. So
this part is not released alone: `windows-port` waits for all of them.

## Review focus

1. A commit made inside a caller's own held-off code: it commits and
   returns, and the caller's limit comes at the caller's end (Task 3).
2. A limit that comes while the commit waits for the manager lock:
   refused, nothing changed (Task 3).
3. A condition signalled as a warning with nothing to muffle it, or a
   warning the view's own code handles: as now (Task 4).
4. An attempt refused by a conflict and tried again: its warnings are not
   issued twice (Task 4).
5. A store closed while an older file could be neither marked nor
   deleted: the next open gives the same values (Task 6).

## Files

- `utilities.lisp`: the macro `holding-off-interrupts`.
- `transactions.lisp`: `%commit`, `cleanup-transaction`'s call, the kept
  warnings, the id file, `settle-unmarked-files`, `apply-transaction-file`.
- `peer-streaming.lisp`: the three users of `with-pulled-writes`.
- `package.lisp`, `conditions.lisp`.
- Create `tests/commit-steps-tests.lisp`, `tests/commit-kill.sh`,
  `tests/commit-kill.lisp`, `docs/commit-steps.md`.
- `tests/applied-flag-tests.lisp`, `tests/perf/benchmarks.lisp`,
  `tests/perf/run-bench.sh`, `tests/windows-suites.txt`, `graph-db.asd`.

---

### Task 1: The speed before

**Files:** `tests/perf/benchmarks.lisp`, `tests/perf/run-bench.sh`,
`docs/perf-baselines.md`, `tests/perf/results/`

**Produces:** `(bench-commit-steps)`, labels `commit-1-plain`,
`commit-1-indexed`, `commit-100-plain`, `commit-100-indexed`.

- [x] **Step 1:** Write `bench-commit-steps`: transactions of 1 and of 100
  creates, on a type with no index and on one with a summing view, an
  `:index`, a `:unique`, a geometry and a vector slot; `(scale 1000)`
  transactions of 1 and `(scale 50)` of 100, each cell in a graph of its
  own. Add its name to `run-bench.sh`.
- [x] **Step 2:** Run it on Windows and on Linux, three times each.
  Expected: four labels a run. Keep the median run as
  `results/commit-steps-before-<label>-<sha>.report`.
- [x] **Step 3:** Commit: `perf: bench a commit's steps, and the numbers
  before (GH #10029)`.

### Task 2: A fault before each step

**Files:** create `tests/commit-steps-tests.lisp` (`commit-steps-suite`, in
`graph-db-suite`); `graph-db.asd`; `tests/windows-suites.txt`

**Produces:**
- `*cs-steps*`: a list of `(FUNCTION NTH)`, the fault coming before the
  NTH call, all in `graph-db`:

```lisp
(defparameter *cs-steps*
  '((prepare-count-pass 1) (apply-tx-write 1) (add-node-to-indexes 1)
    (lhash-insert 1) (finalize-node 1) (apply-tx-write 2)
    (archive-node-version 1) (lhash-update 1) (apply-tx-write 4)
    (apply-tx-write-to-views 1) (add-to-views 1) (update-in-views 1)
    (apply-tx-write-to-views 4) (apply-tx-write-to-spatial-index 1)
    (apply-tx-write-to-spatial-index 3)
    (apply-tx-write-to-vector-segments 1)
    (apply-tx-write-to-vector-segments 3)
    (apply-tx-write-to-unique-indexes 1)
    (apply-tx-write-to-unique-indexes 3)
    (apply-tx-write-to-secondary-indexes 1)
    (apply-tx-write-to-secondary-indexes 3) (finish-count-pass 1)
    (reap-old-versions 1) (persist-highest-transaction-id 1)
    (%flag-transaction-file 1)))
```

- `(%cs-broken fault &key (steps *cs-steps*) (role :commit))` => the steps
  after which the store is not whole, each `(STEP OUTCOME NOW THEN)`.
  FAULT is `:error`, `:limit`, `:warning` or `:thread-end`; ROLE is
  `:commit`, `:memory`, `:peer`, `:replay`, `:slave` or `:pull`.
- `(%cs-state g)` => a plist of what each way to read gives: scan, edges,
  unique lookup, index lookup, index range, view rows, totals by key, the
  total over all, near a point, nearest vectors, counts.

A step is **whole** when the state now and after a close and an open are
the same, and that is: after `:ok`, the state of a clean commit; after an
error, the state before; after `:limit`, `:warning` or `:thread-end`,
either of the two. A clean commit in a store of its own gives both states,
so nothing is worked out by hand. `:limit` interrupts its own thread with
`bt:interrupt-thread`, so it lands exactly there and nothing sleeps.

- [x] **Step 1:** Write the helpers and two tests:

```lisp
(test a-commit-that-nothing-stops-is-whole
  (is (null (%cs-broken :none :steps '((prepare-count-pass 1))))))

(test an-error-in-the-writing-still-breaks-these-steps
  "What parts 3 to 5 of GH #10029 are to mend.  A step that is mended
fails here until it is taken off the list."
  (is (equal *cs-broken-by-an-error*
             (mapcar #'first (%cs-broken :error)))))
```

  with `*cs-broken-by-an-error*` = every step but the last.
- [x] **Step 2:** Run `tests/windows.sh commit-steps-suite`. Expected: ok.
  Then take `(finish-count-pass 1)` off the expected list and run again.
  Expected: FAILED; put it back.
- [x] **Step 3:** Commit: `tests: a fault before each step of a commit (GH
  #10029)`.

### Task 3: Hold off time limits and thread ends

**Files:** `utilities.lisp`; `transactions.lisp` (`%commit`,
`call-with-transaction`, `apply-transaction-file`); `peer-streaming.lisp`;
`package.lisp`; tests in `tests/commit-steps-tests.lisp`

**Produces:**
- `(holding-off-interrupts &body body)`, macro, exported from nowhere:

```lisp
#+sbcl      `(sb-sys:with-deadline (:seconds nil :override t)
               (sb-sys:without-interrupts ,@body))
#+ccl       `(ccl:without-interrupts ,@body)
#+ecl       `(mp:without-interrupts ,@body)
#+lispworks `(mp:with-interrupts-blocked ,@body)   ; not tried
#-(or sbcl ccl ecl lispworks) `(progn ,@body)
```

- `(transaction-committed-p tx)`, exported: true once TX has taken effect.

- [x] **Step 1:** Write the tests; `few` is the steps `(apply-tx-write 2)`,
  `(add-to-views 1)`, `(apply-tx-write-to-unique-indexes 1)`,
  `(persist-highest-transaction-id 1)`:

```lisp
(test held-off-work-is-finished-first)          ; every Lisp
(test a-deadline-does-not-cut-held-off-work)    ; #+sbcl, a busy lock
(test a-time-limit-leaves-no-part-of-a-commit
  (is (null (%cs-broken :limit))))
(test the-end-of-its-thread-leaves-no-part-of-a-commit
  (is (null (%cs-broken :thread-end :steps few))))
(test a-time-limit-leaves-no-part-in-the-other-ways-in
  (dolist (role '(:memory :peer :replay :slave :pull))
    (is (null (%cs-broken :limit :role role :steps few)) "~A" role)))
(test a-limit-that-waits-for-the-lock-refuses-the-commit)
(test a-commit-inside-held-off-code-commits
  "The caller's limit comes when the caller's code ends.")
(test a-limit-in-the-clean-up-leaves-no-log-file)
(test a-transaction-says-whether-it-took-effect
  "NIL in its body and after a refusal; T after a limit that came late.")
```

- [x] **Step 2:** Run the suite. Expected: the six about a commit fail,
  `a-time-limit-leaves-no-part-of-a-commit` with 24 steps.
- [x] **Step 3:** In `%commit`, hold off from the call of
  `finalize-tx-persistence` to the mark, and set the state to `:committed`
  inside, after the mark. Nothing before the rename is held off. In
  `call-with-transaction` hold off the call of `cleanup-transaction`. In
  `apply-transaction-file` hold off the apply and the mark. In
  `apply-peer-create-writes`, `apply-peer-authored-op` and
  `apply-peer-purge` hold off from `with-pulled-writes` to the end of what
  the manager lock covers.
- [x] **Step 4:** Run the suite on Windows, and on Linux with SBCL, CCL and
  ECL. Expected: ok. Then `applied-flag-suite`, `memory-graph-suite`,
  `replicated-apply-suite`, `open-hygiene-suite`, `acid-suite` and the
  peer suites. Expected: ok.
- [x] **Step 5:** Commit: `transactions: a time limit waits until a commit
  is whole (GH #10029)`.

### Task 4: Warnings wait too

**Files:** `transactions.lisp`, `peer-streaming.lisp`, the suite

**Produces:** `(kept-warnings tx)`, the warnings of a commit, oldest first;
macro `(keeping-warnings (collect) &body body)`, which hands each warning
to the function COLLECT, logs it with `log:warn` and muffles it. One
without a `muffle-warning` restart passes by.

- [x] **Step 1:** Write the tests:

```lisp
(test a-warning-leaves-no-part-of-a-commit
  (is (null (%cs-broken :warning))))
(test a-warning-is-heard-after-the-hooks
  "A handler that leaves then finds the commit made, the hook run and the
manager lock free.")
(test a-refused-attempts-warnings-are-not-repeated)
(test a-warning-without-a-restart-passes-by)
(test a-warning-that-a-view-handles-itself-is-not-kept)
(test a-warning-in-a-pull-leaves-no-part-of-it)
```

- [x] **Step 2:** Run. Expected: FAILED, the first with 25 steps.
- [x] **Step 3:** Keep the warnings of `%commit` from the taking of the
  manager lock on. `call-with-transaction` issues them with `warn`, last of
  all, and only for the attempt that committed. The three pulls issue
  theirs once they have released the manager lock.
- [x] **Step 4:** Run the suite, and `spatial-index-suite` and
  `segment-integration-suite`, whose coarsening and adoption warnings come
  from a commit. Expected: ok.
- [x] **Step 5:** Commit: `transactions: a warning in a commit is issued
  after it (GH #10029)`.

### Task 5: The id file is open before the commit point

**Files:** `transactions.lisp`, the suite

**Produces:** macro `(with-id-file (graph) &body body)`: opens GRAPH's
`transaction-id.dat` with `%posix-reopen` and `+o-creat+ +o-wronly+`, binds
`*id-file*` to the descriptor, closes it on every way out.
`%write-highest-transaction-id` writes through `*id-file*` when it is
GRAPH's, and else as now.

- [x] **Step 1:** Write the tests:

```lisp
(test a-commit-that-cannot-open-its-id-file-changes-nothing
  "An error to the caller; the state before, now and after an open.")
(test the-id-file-is-not-opened-after-the-commit-point
  "For a commit, a replay and a slave's apply.")
```

- [x] **Step 2:** Run. Expected: both FAILED.
- [x] **Step 3:** Wrap `%commit`'s part from before
  `finalize-tx-persistence`, `apply-transaction-file` and the pulls.
- [x] **Step 4:** Run the suite; `system-clock-suite` on Windows and
  `detach-suite` on Linux, which delete and replace the file. Expected: ok.
- [x] **Step 5:** Commit: `transactions: open the id file before a commit
  takes effect (GH #10029)`.

### Task 6: Settle an older log file first

**Files:** `transactions.lisp`, `conditions.lisp`, `package.lisp`,
`tests/applied-flag-tests.lisp`

**Produces:** `(unmarked-files tm)`, the log files whose mark failed;
`(settle-unmarked-files tm)`, which under the manager lock marks or deletes
each, or signals `older-transaction-unsettled-error` (exported; readers
`older-transaction-file`, `older-transaction-cause`).

- [x] **Step 1:** Write the tests:

```lisp
(test a-newer-commit-waits-for-an-older-file-to-be-settled
  "Mark and delete both fail: the first commit stands, the second is
refused and changes nothing.  Once either works, the next goes on, and a
kill then brings back nothing old.")
(test a-refused-transactions-file-is-settled-first-too)   ; a master's log
(test an-unsettled-file-does-not-change-what-an-open-finds)
```

- [x] **Step 2:** Run. Expected: the first two FAILED: the second commit
  goes ahead.
- [x] **Step 3:** `%commit` calls `settle-unmarked-files` first under the
  manager lock. Both places that log a failed mark add the file. A memory
  graph's files are never marked and never added.
- [x] **Step 4:** Run `applied-flag-suite` and `acid-suite`. Expected: ok.
- [x] **Step 5:** Commit: `transactions: settle an older log file before a
  newer commit (GH #10029)`.

### Task 7: A real kill at each step

**Files:** create `tests/commit-kill.sh`, `tests/commit-kill.lisp`

- [x] **Step 1:** Write the script on the pattern of `lhash-split-kill.sh`:
  for each of `*cs-steps*`, a process stops before the step and says so, is
  killed, and a new one opens the store and prints `CHECK step=...
  state=before|after|part differs=...`. `CK_JOBS` runs several at once
  (default 1). It exits 0 when every state is the one before or after.
  View totals are compared apart and printed as `totals=wrong (#10039)`,
  which part 3 turns into a failure.
- [x] **Step 2:** Run it on Windows, and on Linux with `CK_JOBS=4`.
  Expected: 25 rounds, none `part`.
- [x] **Step 3:** Make it see: with the mark written before the apply, run
  the round of `(add-to-views 1)`. Expected: `state=part` and exit 1. Undo.
- [x] **Step 4:** Commit: `tests: kill a commit at each of its steps (GH
  #10029)`.

### Task 8: Docs, the speed after, and the whole of it

**Files:** `docs/commit-steps.md`, the manual, `docs/windows.md`,
`tests/README.md`, `CHANGELOG.md`, `docs/perf-baselines.md`

- [x] **Step 1:** Write `docs/commit-steps.md`: the ten steps of the spec's
  section 3 with the function that does each, and the locks that step 8
  takes, traced on 2026-12-24: the manager's, the transaction's own, those
  of the `ve`, `vev` and type indexes, the linear hashes' (count, split,
  overflow, bucket), each view's, each vector segment's, the allocator's,
  the id file's, the read pins'. For each: who else takes it, and whether
  they can keep it while they run application code or wait. Part 4 needs
  the answer for views, segments and splits.
- [x] **Step 2:** The manual: what a time limit round a transaction means
  now, `transaction-committed-p`, and that a hook can still be cut short.
- [x] **Step 3:** Run `bench-commit-steps` before and after, alternately,
  three times each on Windows and Linux. Expected: within 5 %. More is
  looked into, not explained away.
- [x] **Step 4:** Run `tests/coverage.sh` and `coverage-report.py changed`:
  each line it lists gets a test or a reason. Take each new line of the
  engine out in turn and see its test fail.
- [x] **Step 5:** The full Windows list, the full suite on Linux, the build
  warnings, both older kill scripts. Expected: ok.
- [x] **Step 6:** One review of the whole branch by a fresh reviewer; fix
  what it finds; merge into `windows-port` locally; hand over.
