# A Tried Lock That Does Not Starve a Sleeper: Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** A thread asleep on a tried lock that has been passed more
than its patience is handed the lock, so that trying no longer
lengthens the worst wait (GH #10063).

**Architecture:** `tried-lock.lisp`'s lock gains a count of turns, a
queue of sleeping takes and a reservation, with a small lock of their
own. The SBCL mutex stays the lock; the reservation says who may run
under it next. The design is checked with TLA+ before the code.

**Tech Stack:** Common Lisp; SBCL's `sb-thread` (mutex, semaphore,
`grab-mutex`), `sb-sys:without-interrupts`; TLA+ and PlusCal, checked
with TLC (`tla2tools.jar` 1.7.4, Java 17).

**Spec:** `docs/superpowers/specs/2026-12-24-fair-tried-lock-design.md`.

## Global Constraints

- On the branch `manager-lock-10056`, in its worktree; one commit a
  task or more. No push.
- The spec's values: `*lock-patience*` 4; a sleeper's patience is that
  many times the threads waiting (trying or asleep) when it joined,
  and at least 16; a sleeper looks again by itself after 50 ms;
  handed over on **more than** its patience.
- The spec's bar, section 2: on each of three machines, 4 and 16
  writers, the longest wait of a writer and of the reader no more
  than twice the plain lock's in the same run; commits a second
  within a tenth of the same setting on c1cec19.
- SBCL only; the `#-sbcl` arm stays the plain recursive lock.
- The names `make-tried-lock`, `call-with-tried-lock`,
  `with-tried-lock`, `tried-lock-mutex`, `tried-lock-tries`,
  `tried-lock-sleeps`, `tried-lock-trying`, `*lock-tries*`,
  `*lock-triers*`, `*processors-online*` keep their meaning: the
  manager's uses and the existing tests do not change.
- Lisp: spaces, 80 columns, terse comments pointing at GH #10063 and
  the spec. No host name in a file or a commit message.
- A function a test swaps is declaimed `notinline`. Grep before naming
  a test or helper.
- Watch each test fail without its code. Mutants one process each,
  never beside a build of the same checkout. Before the handoff:
  `tests/coverage.sh` and `tests/coverage-report.py changed DIR BASE`.
- ECL and CCL are not run; the handoff says so.

## Review Focus

1. **A wake that is lost**: a sleeper that joins as the holder lets
   go. Model (task 1) and test (task 2).
2. **A reservation that outlives its sleeper**: the sleeper leaves on
   a time limit while the lock is kept for it. Model and test (task 3).
3. **A thread that runs under a reserved lock** that is not its own.
   Model and test (task 2).
4. **Throughput given away**: a hand-over at every turn, when patience
   is too small for the number of waiters. Measured (task 5).
5. **A take from an interrupt handler of a sleeping thread**, and a
   plain take of the mutex by other code. Tests (task 3).

---

### Task 1: The model

**Files:**
- Create: `docs/tla/TriedLock.tla`, `docs/tla/check-tried-lock.sh`
- Modify: `docs/tla/README.md` (a section, after Commit's)

**Interfaces:**
- Produces: the protocol the code follows, as PlusCal in the spec's
  comment: constants `Threads` (3), `Patience` (2 in the model),
  `MayLeave`; variables `holder`, `queue` (a sequence of threads),
  `reserved` (a thread or none), `turns`, `joined[t]`, `woken[t]`,
  `passed[t]`. Rule switches, each TRUE in the design: `Reserve`,
  `LookAfterTake`, `JoinThenTry`, `LeaverDropsReservation`,
  `LeaverPassesWake`.

- [ ] **Step 1: Write the spec.** Each thread loops: want; take if
  free (and, with `LookAfterTake`, let go if `reserved` is another);
  either try again or join the queue (with `JoinThenTry`: join, then
  one more take; without: take, then join); wait for `woken`; critical
  section; release (reserve for the head when it was passed more than
  `Patience`, free the mutex, wake the head). With `MayLeave`, a
  waiting thread may leave at any step.
- [ ] **Step 2: The properties**, as the spec's section 6 lists them:
  `OneHolder`; `ReservedIsQueued`; `NoLostWake` (mutex free and the
  queue not empty implies a woken or reserved sleeper, or a thread
  about to take); `OnlyTheReserved` (no other thread enters the
  critical section while `reserved` is set); `Bounded`
  (`passed[t] <= Patience + its place in the queue at joining`); and
  under weak fairness `EveryoneGetsIt`.
- [ ] **Step 3: `check-tried-lock.sh`**, in `check-commit.sh`'s shape:
  the design (holds); and each switch FALSE in turn with what TLC must
  find: `Reserve` (`Bounded` or `EveryoneGetsIt`), `LookAfterTake`
  (`OnlyTheReserved`), `JoinThenTry` (`NoLostWake`),
  `LeaverDropsReservation` (`ReservedIsQueued` or a deadlock),
  `LeaverPassesWake` (`NoLostWake`).
- [ ] **Step 4: Run it**: `TLA2TOOLS=... docs/tla/check-tried-lock.sh`.
  Expected: every line as its case expects. A rule of the design that
  TLC breaks is a change to the spec document first, then to this
  plan, and Kevin is told at the handoff.
- [ ] **Step 5: Commit** with the README section: what is modelled,
  the sizes, the states, what is not modelled (the 50 ms look, a take
  from a handler, a plain take).

### Task 2: Turns, the queue and the reservation

**Files:**
- Modify: `tried-lock.lisp`, `tests/tried-lock-tests.lisp`

**Interfaces:**
- Produces:
  - `(defvar *lock-patience* 4)`, exported.
  - struct `tried-lock` gains `meta` (a mutex of its own), `turns`
    (a cons), `queue` (a list of `lock-wait`, oldest first),
    `sleeping` (a cons: the queue's length, read without `meta`),
    `reserved` (a `lock-wait` or NIL), and a third count in `counts`.
  - `(defstruct lock-wait thread joined patience semaphore woken)`.
  - `(tried-lock-handed lock)` => how often the lock was reserved.
  - `(tried-lock-turns lock)`, for tests.

- [ ] **Step 1: Failing tests:**
  - `a-sleeper-is-handed-the-lock-within-its-patience`: two threads
    that try for ever, one with `*lock-tries*` 0 that takes the lock
    five times; for each of its takes, turns at the take less turns
    when it joined is at most its patience and two; `tried-lock-handed`
    grew. With `*processors-online*` 8 and `*lock-triers*` 2.
  - `a-reserved-lock-is-not-run-under-by-another`: a holder, a sleeper
    with patience forced over (`*lock-patience*` 0 and the floor bound
    low for the test), and a trier: after the holder lets go, the
    sleeper runs before the trier, though the trier was trying.
  - `turns-count-the-takes-of-threads-that-did-not-hold-it`: a
    recursive take adds none.
  - `a-sleeper-joins-before-its-last-try`: swap the function that
    joins the queue to record that the mutex was tried after it.
- [ ] **Step 2: Run:** `tests/run-suite.sh tried-lock-suite`. Expected:
  they fail on names that do not exist.
- [ ] **Step 3: Implement the spec's section 3** for a thread that
  does not leave. The shape the signatures do not fix:

  ```lisp
  ;; A release: reserve before the mutex is free, wake after.
  (when (plusp (car sleeping))
    (setf head (reserve-for-the-oldest lock)))   ; under META
  (sb-thread:release-mutex mutex)
  (when head (sb-thread:signal-semaphore (lock-wait-semaphore head)))
  ```

  and the take: `grab-mutex :waitp nil`, then under the same
  `without-interrupts` read `reserved`; if it is a wait of another
  thread, `release-mutex` and count nothing.
- [ ] **Step 4: Run** the suite, and the concurrency system in a fresh
  image (`CL_SOURCE_REGISTRY="$PWD//:"`,
  `(asdf:test-system :graph-db/concurrency-test)`). Expected: all pass.
- [ ] **Step 5: Commit.**

### Task 3: Leaving, interrupts, and takes outside the rule

**Files:**
- Modify: `tried-lock.lisp`, `tests/tried-lock-tests.lisp`

**Interfaces:**
- Consumes: task 2's struct and queue.
- Produces: `(defvar *lock-look* 0.05)`: seconds after which a sleeper
  that was not woken looks again. Internal.

- [ ] **Step 1: Failing tests:**
  - `a-sleeper-that-leaves-passes-on-its-reservation`: the lock is
    reserved for a sleeper under `sb-ext:with-timeout`; the limit runs
    out; a second sleeper then has the lock; the queue is empty, the
    reservation NIL and `tried-lock-trying` 0 at the end.
  - `a-sleeper-that-leaves-passes-on-its-wake`: the same with a wake
    and no reservation.
  - `a-plain-take-leaves-nobody-asleep-for-long`: a thread takes the
    mutex with `with-recursive-lock-held`, another sleeps on the tried
    lock, the first lets go: the sleeper has the lock within a second.
  - `a-handler-of-a-sleeping-thread-may-take-the-lock`: a thread
    sleeps with the lock reserved for it and held by a plain taker;
    `sb-thread:interrupt-thread` runs a take in it once the plain
    taker lets go: the take returns, and the reservation is still the
    outer take's until that has the lock.
- [ ] **Step 2: Run.** Expected: the first two hang into their
  30 s bound or fail on the queue; the third fails on time; the
  fourth deadlocks into its bound.
- [ ] **Step 3: Implement the spec's sections 3 (leaving, the same
  thread) and 5.** The wait is
  `(sb-thread:wait-on-semaphore s :timeout *lock-look*)` inside
  `with-local-interrupts`, in a loop; the way out, in one
  `without-interrupts` under `meta`: unqueue, drop a reservation that
  is this wait's, and if it was woken or reserved, pass to the next
  oldest as a release does.
- [ ] **Step 4: Run** the suite three times and the concurrency
  system. Expected: all pass each time.
- [ ] **Step 5: Commit.**

### Task 4: The count in graph-stats, the harness, the record

**Files:**
- Modify: `stats.lisp` (`:manager-lock-handed`),
  `tests/graph-stats-tests.lisp`, `package.lisp` (`*lock-patience*`)
- Create: `tests/perf/lock-waits.lisp` (from the throwaway branch's
  `spike/lock-waits.lisp`); modify `tests/perf/run-bench.sh`
  (`lock-waits`: `WRITERS`, `LOCK_TRIES`, `LOCK_TRIERS`), 
  `tests/perf/README.md`
- Modify: `CHANGELOG.md`, `docs/vivace-graph-v3-doc.org` ("Tuning the
  manager lock": the hand-over, patience, what the counts say),
  `docs/architecture.md`, `CLAUDE.md`

- [ ] **Step 1: Failing test:** `graph-stats` has
  `:manager-lock-handed`, 0 on a fresh store, and
  `*lock-patience*` is external.
- [ ] **Step 2: Run, implement, run.**
- [ ] **Step 3: The harness** runs alone:
  `WRITERS=4 tests/perf/run-bench.sh lock-waits` prints one line:
  commits a second, the fewest and most commits of one writer, the
  median, 99th centile and longest wait, the reader's longest.
- [ ] **Step 4: Write the records. Commit.**

### Task 5: The checks and the numbers

- [ ] **Step 1: Mutation**, one process each: each line of the
  reservation, the look after the take, the join before the last try,
  the way out (unqueue, drop, pass on), the 50 ms look, the same-thread
  rule. Every survivor gets a test or a reason.
- [ ] **Step 2: Under load:** the suite 50 times at load above 30.
  Expected: no red.
- [ ] **Step 3: Whole suite, build warnings, coverage of the changed
  lines.**
- [ ] **Step 4: The three machines**, the plain lock and the fair lock
  with 2 and with 16 trying, by turns, three rounds:
  `bench-commit-writers` and `lock-waits` with 4 and 16 writers. On
  `linux-i7-1` and `linux-xen-1` by this session; on the production
  host by Kevin's run of the staged script (the throwaway branch's
  `spike/run-lock-on-prod.sh` with `SPIKE_WAITS=1`).
- [ ] **Step 5: Against the bar** (Global Constraints). The table goes
  on GH #10063 and into `docs/perf-baselines.md`; the default of
  `*lock-triers*` is proposed from it and brought to Kevin. If the bar
  is missed on any machine, say so and stop: the design is wrong
  somewhere, and that is a question for Kevin, not a tuning job.
