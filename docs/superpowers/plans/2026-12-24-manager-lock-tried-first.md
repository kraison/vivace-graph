# The Manager Lock Is Tried Before a Sleep: Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** A thread that finds the transaction manager's lock taken tries
for it a bounded number of times before it sleeps, so that commits do
not get slower as writers are added (GH #10056).

**Architecture:** One new file holds the primitive: take a recursive
lock, trying first. The transaction manager's three direct uses of its
lock go through it. On SBCL it tries; on CCL, ECL and LispWorks it is
the plain recursive lock, as now.

**Tech Stack:** Common Lisp; SBCL's `sb-thread` (`grab-mutex`,
`holding-mutex-p`, `release-mutex`), `sb-ext:spin-loop-hint`,
`sb-ext:atomic-incf`; bordeaux-threads' recursive lock elsewhere.

**Spec:** `docs/superpowers/specs/2026-12-24-durable-commit-log-design.md`,
section 10 and unit 1 of section 15. This plan is unit 1 only. The
other units are planned once GH #10042 is on `experiment`.

## Global Constraints

- Branch `manager-lock-10056` from `origin/experiment`, in a worktree;
  one commit a task. No push.
- "On SBCL only until it is measured on the others" (spec §14.4): the
  `#-sbcl` arm is today's code, and has an explicit `#+ecl` branch
  wherever a reader conditional wraps a value or a body (CLAUDE.md).
- "The bound is 0 when the runnable threads outnumber the cores"
  (spec §10): built as: no trying while the threads waiting for this
  lock are as many as the processors online.
- The measured value: 20,000 tries (GH #10056's tables were made with
  it). It is the default of `*lock-tries*`.
- A transaction still takes the lock to begin (spec §10): do not change
  `create-transaction`'s locking, only how the lock is taken.
- Lisp: spaces only, 80 columns, terse comments that point at
  GH #10056. No host name in any file or commit message.
- A function a test swaps is declaimed `notinline`.
- Grep `tests/` and `tests/concurrency/` before naming a test or a
  helper: names are shared by a suite's files.
- Run one suite with `tests/run-suite.sh SUITE`; never `fiveam:run!`.
- Watch each test fail without its code. Before the handoff:
  `tests/coverage.sh`, then `tests/coverage-report.py changed DIR BASE`.
- ECL and CCL are not run; the handoff says so.

## Review Focus

1. **A time limit or an interrupt that lands between taking the lock and
   the protected body** must not leave the lock held by a thread that has
   left. Test in task 1.
2. **A thread that already holds the lock** (the lock is recursive:
   `create-transaction` calls `add-transaction` under it) takes it again
   without trying, and its inner release does not free it. Test in task 1.
3. **More waiters than processors**: nobody tries, so a machine with no
   free core does not burn it. Test in task 1.
4. **A thread asleep on the lock while others keep getting it by
   trying** still gets it. Test in task 2.
5. **A non-local exit from the body** (an error, a `throw`, a
   `validation-conflict` retry) releases the lock exactly once. Test in
   task 1.

---

### Task 1: The primitive

**Files:**
- Create: `tried-lock.lisp`
- Modify: `graph-db.asd` (core's `:serial` chain: after `"utilities"`,
  before `"rw-lock"`; depends on `"globals"`)
- Create: `tests/tried-lock-tests.lisp`; add it to `graph-db/test`
  after `"skip-list-tests"` (the main suite: `tests/run-suite.sh` runs
  only its suites, and these tests need no graph)

**Interfaces:**
- Produces:
  - `(defvar *lock-tries* 20000)`: tries before a sleep; 0 or NIL: none.
  - `(defstruct (tried-lock (:constructor %make-tried-lock (mutex))) mutex (waiting (list 0)))`
    and `(make-tried-lock name)` => a `tried-lock` round a recursive lock
    made by `make-recursive-lock`.
  - `(call-with-tried-lock tried-lock function)` => FUNCTION's values,
    with the lock held; recursive.
  - `(with-tried-lock (tried-lock) &body body)`.
  - `(tried-lock-tries)` => how many times a lock was got by trying
    since the image started, and `(tried-lock-sleeps)`, by sleeping. For
    tests and for `graph-stats`; fixnum counters bumped with
    `sb-ext:atomic-incf`, 0 elsewhere.
  - `(processors-online)` => a positive integer, read once
    (`sysconf(_SC_NPROCESSORS_ONLN)` through CFFI; 1 if it fails).
    `*processors-online*` overrides it when bound, for tests.

- [ ] **Step 1: Write the failing tests** in `tried-lock-tests.lisp`,
  package `graph-db/test`, suite `tried-lock-suite` in `graph-db-suite`.
  Threads are made with `bt:make-thread` and joined; a thread that is
  not back in 30 s fails the test.

  - `a-tried-lock-excludes`: 8 threads, each 2,000
    times `(with-tried-lock (l) (setf x (1+ x)))` on a plain variable;
    `(is (= 16000 x))`.
  - `a-tried-lock-is-recursive`: `(with-tried-lock (l) (with-tried-lock (l) ...))`
    returns the inner value; after the inner form the lock is still held
    (`sb-thread:holding-mutex-p`), after the outer it is free.
  - `a-tried-lock-is-free-after-any-way-out`: the body signals; the body
    throws; in each case the mutex has no owner afterwards and another
    thread takes it within a second.
  - `a-time-limit-never-leaves-a-tried-lock-held`: one thread holds the
    lock and releases it every millisecond; a second runs 2,000 times
    `(handler-case (sb-ext:with-timeout 0.0005 (with-tried-lock (l) (incf n))) (sb-ext:timeout () nil))`;
    afterwards the first thread is stopped and
    `(is (null (sb-thread:mutex-owner (tried-lock-mutex l))))`.
  - `nobody-tries-when-the-waiters-fill-the-processors`: with
    `*processors-online*` bound to 1 and two threads contending 500
    times each, `(tried-lock-tries)` does not grow.
  - `a-free-lock-is-got-by-trying`: with `*processors-online*` 8, one
    thread holds the lock 200 times for 50 us each while another takes
    it 200 times: `(tried-lock-tries)` grows.
  - `no-tries-means-the-plain-lock`: with `*lock-tries*` 0 the same run
    grows `(tried-lock-sleeps)` alone.

- [ ] **Step 2: Run them:** `tests/run-suite.sh tried-lock-suite`.
  Expected: the build fails, `tried-lock.lisp` is not there.

- [ ] **Step 3: Implement `tried-lock.lisp`.** The one part the
  signatures do not fix, on SBCL:

  ```lisp
  ;; No interrupt between the grab and the protected body (GH #10056).
  (sb-sys:without-interrupts
    (when (sb-thread:grab-mutex mutex :waitp nil)
      (return-from call-with-tried-lock
        (unwind-protect
             (sb-sys:with-local-interrupts (funcall function))
          (sb-thread:release-mutex mutex)))))
  ```

  inside the loop of at most `*lock-tries*` passes, each followed by
  `(sb-ext:spin-loop-hint)`. Before the loop: a thread that holds the
  mutex calls FUNCTION at once; one that finds `(car waiting)` at or
  above `(processors-online)` goes straight to
  `with-recursive-lock-held`. `(car waiting)` is raised with
  `sb-ext:atomic-incf` for as long as a thread tries or sleeps, and
  lowered in an `unwind-protect`. `#-sbcl`: `with-recursive-lock-held`
  and nothing else.

- [ ] **Step 4: Run them again.** Expected: 7 tests pass. Then remove
  the `without-interrupts` and see
  `a-time-limit-never-leaves-a-tried-lock-held` fail; put it back.

- [ ] **Step 5: Commit**: `tried-lock.lisp`, `graph-db.asd`, the test
  file. "A recursive lock that is tried before a sleep (#10056)".

### Task 2: The manager lock

**Files:**
- Modify: `transactions.lisp`: the `lock` slot of `transaction-manager`
  (its `:initform`, line 3161); `call-with-transaction-manager-lock`
  (3306); `create-transaction` (3537); `peer-observe-epoch` (2772)
- Modify: `tests/concurrency/transaction-tests.lisp`

**Interfaces:**
- Consumes: `make-tried-lock`, `call-with-tried-lock`, `with-tried-lock`,
  `tried-lock-mutex`, `tried-lock-tries`.
- Produces: `(lock transaction-manager)` is a `tried-lock`. Nothing else
  in the engine reads that slot (checked: three uses, all in
  `transactions.lisp`); a test that takes the mutex itself uses
  `(tried-lock-mutex (lock tm))`.

- [ ] **Step 1: Write the failing tests** in `transaction-tests.lisp`:

  - `commits-of-many-writers-take-the-lock-by-trying`: 8 threads, each
    200 transactions that edit a node of its own; every edit is there
    afterwards, no transaction was retried, and `(tried-lock-tries)`
    grew. (Skipped with a reason when `(processors-online)` is 1.)
  - `a-sleeper-gets-the-manager-lock`: with `*processors-online*` bound
    to 3 for two threads that commit in a loop and a third started with
    `*lock-tries*` 0: the third's one commit returns within 10 s while
    the two still run.
  - `a-commit-under-a-time-limit-leaves-the-manager-lock-free`: 4
    threads commit under `sb-ext:with-timeout 0.001`, 500 times each;
    afterwards a plain commit succeeds and the mutex has no owner.

- [ ] **Step 2: Run** `(asdf:test-system :graph-db/concurrency-test)`
  in a fresh image started in the worktree, with
  `CL_SOURCE_REGISTRY="$PWD//:"` (the tests are in
  `concurrent-transaction-suite`; `tests/run-suite.sh` does not run this
  system). Expected: the first fails on `tried-lock-tries` not growing;
  the others signal a type error on `tried-lock-mutex` of a plain lock.

- [ ] **Step 3: Change the four places.** The slot's initform becomes
  `(make-tried-lock "transaction manager lock")`; each
  `(with-recursive-lock-held ((lock tm)) ...)` becomes
  `(with-tried-lock ((lock tm)) ...)`, and
  `call-with-transaction-manager-lock`'s method calls
  `call-with-tried-lock`. Grep the repository, tests included, for other
  readers of `(lock ` on a manager and for `graph-db::lock`, and move
  each.

- [ ] **Step 4: Run** the concurrency system again, then
  `(asdf:test-system :graph-db/acid-test)`, `(asdf:test-system :graph-db)`
  and `tests/check-build-warnings.sh`, one image at a time. Expected: no
  failure, no warning.

- [ ] **Step 5: Commit.** "The manager lock is tried before a sleep
  (#10056)".

### Task 3: The measurement, and the record

**Files:**
- Modify: `tests/perf/benchmarks.lisp` (a bench), `tests/perf/suite.lisp`
  (`*perf-suite-generation*` 5 to 6), `tests/perf/README.md`
- Modify: `CHANGELOG.md` (Unreleased, Changed), `docs/vivace-graph-v3-doc.org`
  (the transactions chapter, where the manager lock is described),
  `docs/architecture.md` (the threads and locks figure's text),
  `docs/perf-baselines.md`

**Interfaces:**
- Consumes: `*lock-tries*`.
- Produces: `(bench-commit-writers)`, run by `run-perf`: three results,
  `commit-writers-1`, `-4` and `-16`: that many threads, each editing a
  node of its own, `(scale 8000)` commits in all, on a plain disk graph.

- [ ] **Step 1: Add the bench**, shaped as `bench-concurrent-rw`. Run it
  alone: `tests/perf/run-bench.sh bench-commit-writers`. Expected: three
  lines of ops a second.

- [ ] **Step 2: Before and after, by turns**, three rounds each, on the
  machine at hand: `*lock-tries*` 0 against 20000, same build. Put the
  table in the commit message and on GH #10056. On a machine with no
  free core no gain is expected (GH #10056); say which it was.

- [ ] **Step 3: Write the records.** CHANGELOG: what changes for a
  reader (commits no longer get slower as writers are added, on SBCL;
  `*lock-tries*` and what 0 does; the two counters). The manual: the
  manager lock is a recursive lock that is tried first, and why. The
  figure's text likewise. `docs/perf-baselines.md`: the new bench and
  the generation.

- [ ] **Step 4: Commit.** "perf: commit-writers, and the record of the
  tried lock (#10056)".

- [ ] **Step 5: Handoff.** The numbers for the production host come from
  Kevin's run of `tests/perf/run-bench.sh bench-commit-writers` there,
  before and after; ask for it in the handoff, with the command. The
  spec's "16 writers are not slower than one" is held by that baseline
  and `check-perf`, not by a timing assertion in CI: the CI runner
  shares its machine (GH #10022 was such a test).
