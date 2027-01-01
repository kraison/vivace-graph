# The Writers' Gate and `checkpoint-graph`: Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** `checkpoint-graph` leaves a whole copy of a store's files in
`checkpoints/<id>/`, taken with writers held and readers running, and
the store's log is kept above it (#10119, unit 2 of the checkpoint
design, #10082; tracker #10085). Nothing restores from it yet: that is
unit 3.

**Architecture:** One new file, `store-gate.lisp`, holds a gate that
every writer of a store's held files passes and that a checkpoint
closes. The gate is the outermost lock of a store: a writer enters it
before the manager's lock and before any lock of one structure. A
second new file, `checkpoint.lisp`, takes the checkpoint by the
design's eight steps, with unit 1's walk (`store-flush.lisp`) saying
which files a checkpoint holds. A switch for the tests, the tripwire,
catches a writer that the gate missed.

**Tech Stack:** Common Lisp (SBCL first; `#+ccl`, `#+ecl` arms kept),
FiveAM, bordeaux-threads, the copy and flush primitives that exist
(`%copy-file-sparse`, `%posix-data-extents`, `flush-store-files`).

**Spec:** `docs/superpowers/specs/2026-12-31-checkpoints-design.md`,
sections 5, 7 and 16 (points 6 to 12, and 14). The facts this plan
argues from are in
`docs/superpowers/notes/2026-12-31-checkpoints-audits.md`, Part 1: its
rows (A1 to P1, R1 to R5) are named below. Its line numbers are those
of 8b4e72f1; find each function by name.

**Status:** approved by Kevin 2027-01-01 ("All approved, proceed"), with
the production host's run of task 10; built 2027-01-01 on the branch
`checkpoints-2-10119`. What was built, and where it differs from what
is written below, is in "Built" at the end.

## Global Constraints

- Lisp: spaces only, 80 columns, terse comments that point to the
  spec or the issue.
- No host names in any file, commit message or issue text: "the
  development host", "the production host".
- Never weaken a test. Each new test is seen to fail with its fix
  removed before it is trusted.
- Run the suites a task names, with `tests/run-suite.sh SUITE`, never
  the whole main suite by hand. A run under ten minutes in the
  foreground; a longer one in `systemd-run --user`.
- `linear-hash.lisp` and `bplus-tree.lisp` are not touched.
- `posix.lisp` and `win32.lisp` change together: a function added to
  one goes into the other under the same name.
- Windows, ECL and CCL are not run in this unit; the handoff says so.
- One commit per task, with the session's attribution lines. Docs
  travel with the code: the CHANGELOG entry is written in the task
  that changes behaviour, the manual and the figures in task 11.
- Nothing is merged or pushed without Kevin's word.

## What this unit decides (mine, for Kevin to see)

The first four change what the design said or what he was told.

1. **A transaction that only read does not wait at the gate.** Its
   commit has no record, but today it draws an id and writes the mark
   (`transaction-id.dat`). That one write goes on while a checkpoint
   copies. So the checkpoint does not copy the mark's file: it writes
   the copy's own, with the mark it read once the writers were held.
   Without this every `with-transaction` that only reads would wait
   for the copy, against the design's choice 5. Such a commit writes
   one more file today, on a store with a count declaration: a record
   in `count-journal.dat`, of a plan that is empty. It stops writing
   that record (task 4).
2. **No read grows a file.** A scan that asks the type index for a
   type id past its table answers "none" and extends nothing (R1);
   only a write grows the table. Of the two reads that I said would
   wait, one is left: a count lookup that finds stale counts and
   rebuilds them (R2).
3. **A hub's `disclosed/` is not held by a checkpoint**, and each of
   its writes is flushed (the design's point 14, moved here from unit
   3, since it decides whether a hub's serving of a pull waits at the
   gate: it does not). A served pull then pays two flushes.
4. **The log above a checkpoint is kept without a bound in this
   unit.** The rule that gives a checkpoint up, and the store's own
   thread, are unit 5's. Until then no store takes a checkpoint unless
   a caller asks, so nothing on `experiment` changes for a consumer
   that does not call `checkpoint-graph`.
5. **The gate is entered before every other lock of the store**, the
   manager's first of all. A thread that waited at a closed gate with
   the manager's lock in hand would stop every reader, and could stop
   the checkpoint for good. Under the tripwire a thread that enters
   the gate with one of the store's locks in hand signals.
6. **A long writer that holds no manager lock takes the gate piece by
   piece**: `gc-heap`, the batched segment rebuild, `recreate-graph`.
   Between two pieces the files are as a kill would leave them, which
   is all a checkpoint asks. The two compactions and the rebuilds
   that hold the manager's lock take it whole.
7. **The tripwire has three parts**, all behind one switch that the
   tests' shared system turns on: the lock-order check of 5; a check
   in `mmap.lisp`'s writes and in the writers of whole files, which
   names the writer; and a fingerprint of the held files before and
   after the copy, which catches a writer of any kind. Nothing is
   added to `linear-hash.lisp` or `bplus-tree.lisp`.
8. **One checkpoint of a store at a time; a close waits for it.** A
   checkpoint asked for when no writer has passed the gate since the
   last one returns that one's id and copies nothing. One whose id is
   the last one's (the writers since had no record) takes its place.
9. **An open clears `checkpoints/` of all but the newest whole
   one**, before its log lets go of anything, and reads that one's
   id. It restores nothing (unit 3).
10. **Two files are written outside the gate:** the mark of a commit
    without a record (1), and `policy.dat`, whose writer takes a
    location and no store; it becomes a whole-file replace. A copy
    leaves out names that end in `.tmp`.
11. **A whole-directory copy leaves `checkpoints/` out and is
    flushed** (`%copy-directory-tree`; unit 1's review, point 7).
12. **A memory graph has a gate too**, against the design's section
    5. Its checkpoint also copies its other files, at every checkpoint
    and so at every close, and several writers of those files hold no
    manager lock (the schema, the views, a peer's files, the segment
    rebuilds). Its checkpoint closes the gate and then takes the
    manager's lock, as it does today; nobody waits who does not wait
    now. `checkpoint-graph` on a memory graph is
    `checkpoint-memory-graph`. Task 1 measures a close before; if a
    close gets more than a tenth slower, the numbers go to Kevin.
13. **The rates are measured on the production host too**, before the
    handoff: the gate is in every commit. His approval of this plan is
    asked as his word for that run, as for unit 1's.
14. **TLA+ and the model-based test wait for unit 3**: their rule is
    about the store after a restore.
15. **The room is asked through a new function**, `%volume-room`.
    `%disk-room` stays as it is: every commit calls it, and on Linux
    and macOS it answers "not known" today, so a real answer there
    would add a check, and a refusal below 256 MiB free, to every
    commit.
16. **A device's sync can time out during a long checkpoint**: its
    writer thread waits at the gate, and the sync gives up after 300 s
    without progress. It is tried again by its caller as today. No
    store of the production host is a device.

## Review Focus

Each line is pinned by a test in the task named.

1. A copy of a file that is mapped and has pages not yet written back
   holds those pages (the copy reads data extents; task 7:
   `checkpoint-holds-unsynced-pages`).
2. A writer killed, or cut by a time limit, while it waits at the gate
   or is past it leaves the gate's count right (task 2:
   `gate-count-survives-an-interrupt`).
3. A checkpoint asked for from inside a write (an after-apply hook,
   a view's map function during a rebuild), or by a thread that holds
   the manager's lock, signals and does not wait for itself (task 2:
   `gate-close-from-inside-signals`,
   `gate-close-under-the-manager-lock-signals`).
4. A store that stops, or whose log falls in doubt, while its files
   are copied yields no checkpoint (task 7:
   `checkpoint-of-a-store-that-stops-fails`).
5. A second checkpoint of an idle store, and a checkpoint cut after
   each step followed by an open, leave exactly one whole directory:
   the new one or the one before (task 7:
   `checkpoint-cut-at-each-step`).

## Files

- Create `store-gate.lisp` (after `"store-flush"` in `graph-db.asd`):
  the gate, the tripwire's switch and checks.
- Create `checkpoint.lisp` (after `"transactions"`): the checkpoint of
  a store on disk, its id, the open's sweep.
- Create `tests/store-gate-tests.lisp`, `tests/checkpoint-tests.lisp`
  (suites `store-gate-suite`, `checkpoint-suite`; registered after
  `"store-flush-tests"`), `tests/perf/checkpoint-bench.lisp` and `.sh`.
- Modify: `graph-class.lisp` (slots), `transactions.lisp`,
  `transaction-streaming.lisp`, `peer-streaming.lisp`,
  `peer-merge.lisp`, `peer-disclosure.lisp`, `schema.lisp`,
  `views.lisp`, `index.lisp`, `unique-constraint.lisp`,
  `count-index.lisp`, `segment.lisp`, `gc.lisp`, `vertex.lisp`,
  `edge.lisp`, `type-index.lisp`, `txn-log.lisp`,
  `transaction-restore.lisp`, `store-migration.lisp`,
  `shadow-store.lisp`, `graph.lisp`, `memory-graph.lisp`, `mmap.lisp`,
  `store-flush.lisp`, `posix.lisp`, `win32.lisp`, `conditions.lisp`,
  `package.lisp`, `tests/scratch.lisp`, `graph-db.asd`.

Helper names in the tests begin `%sg-` and `%ck-`; grep `tests/` for
both before the first one is written (CLAUDE.md, engine traps).

---

### Task 1: The numbers before

**Files:** none changed; the numbers go on #10119.

- [ ] **Step 1:** On the development host, at `experiment`
  (15f0e78e): `tests/perf/run-bench.sh bench-commit-writers` at normal
  scale, three runs; `tests/perf/close-flush-bench.sh .`, three runs;
  and the wall time of a memory graph's close after 2,000 commits to a
  store with one vector slot of 10,000 vectors (a one-off script in
  the scratchpad, kept for task 10's rerun).
- [ ] **Step 2:** Post the three tables on #10119 as "before".

### Task 2: The gate

**Files:** create `store-gate.lisp`, `tests/store-gate-tests.lisp`;
modify `graph-db.asd`, `graph-class.lisp`, `memory-graph.lisp`,
`conditions.lisp`, `package.lisp`.

**Interfaces, produced:**

```lisp
(defstruct (store-gate (:constructor make-store-gate ())) ...)
;; slots: lock, opened (condition), drained (condition),
;; inside (fixnum, writers past it), closed-by (thread or NIL)
;; and passes (writers that entered from outside, ever)
(defvar *gates-entered* '())   ; the gates this thread is past
(defun graph-gate (graph))      ; its gate, on disk or in memory;
                                ; NIL for NIL and for a graph
                                ; whose slot is not bound
(defun call-with-store-gate (function graph))
(defmacro with-store-gate ((graph) &body body))
(defun close-store-gate (gate))  ; waits for the writers past it
(defun open-store-gate (gate))
(defmacro with-store-gate-closed ((gate) &body body))
(defun store-gate-closed-p (gate))
(define-condition checkpoint-inside-write-error (error) ...)
```

- `call-with-store-gate` with no gate, or with the gate in
  `*gates-entered*`, calls FUNCTION and nothing more. Otherwise it
  waits while `closed-by` is set, raises `inside`, binds
  `*gates-entered*`, calls FUNCTION, and lowers `inside` on every way
  out, waking `drained` at zero. The count and the flag that says this
  thread raised it change under `holding-off-interrupts`; the wait
  itself is open to interrupts and deadlines.
- A thread that closed the gate and then enters it signals an `error`:
  the checkpoint writes none of the store's files.
- `close-store-gate` from a thread that is past the gate signals
  `checkpoint-inside-write-error`; `checkpoint-graph` signals the same
  when its thread holds the store's manager lock (SBCL:
  `sb-thread:holding-mutex-p` on `(tried-lock-mutex (lock tm))`),
  with or without the tripwire. Otherwise it sets `closed-by`
  (waiting for another closer first) and waits until `inside` is zero.
  If its wait is cut, it opens the gate again.
- `graph` gets a slot `gate`, initform `(make-store-gate)`, and a slot
  `checkpoint-lock`, a recursive lock. A memory graph has both.

- [ ] **Step 1: the failing tests** (`store-gate-suite`), each with
  real threads and a timeout of 10 s on every wait:
  - `gate-lets-writers-through-when-open`: 8 threads each enter 1,000
    times; `inside` is 0 at the end.
  - `gate-closed-holds-writers`: close; a writer started after is not
    past it after 0.2 s; open; it finishes.
  - `gate-close-waits-for-writers-past-it`: a writer inside sleeps on
    a semaphore; `close-store-gate` in another thread has not returned
    after 0.2 s; release; it returns.
  - `gate-reentry-is-free`: a thread inside enters again while another
    thread is waiting to close; it does not block.
  - `gate-count-survives-an-interrupt`: a writer waiting at a closed
    gate is ended with `bt:interrupt-thread` and a non-local exit, and
    one past the gate likewise; after an open, `inside` is 0 and a new
    close returns at once.
  - `gate-close-from-inside-signals`: `checkpoint-inside-write-error`.
  - `gate-counts-its-passes`: an entry from outside raises `passes`
    by one, an entry from inside by none.
  - `gate-closer-may-not-write`: entering from the closing thread
    signals.
  - `gate-without-a-graph-is-none`: for NIL and for a graph whose
    slot is not bound, `with-store-gate` runs its body.
- [ ] **Step 2:** `tests/run-suite.sh store-gate-suite`. Expected: the
  file does not load (no `make-store-gate`).
- [ ] **Step 3:** write `store-gate.lisp` to the interfaces above, the
  slots and the conditions; export `checkpoint-inside-write-error`.
- [ ] **Step 4:** the suite passes; `tests/check-build-warnings.sh`
  prints nothing.
- [ ] **Step 5:** commit.

### Task 3: The tripwire

**Files:** `store-gate.lisp`, `mmap.lisp`, `tests/scratch.lisp`,
`tests/store-gate-tests.lisp`, `conditions.lisp`.

**Interfaces, produced:**

```lisp
(defvar *gate-tripwire* nil)      ; the tests' switch
(defvar *tripwire-roots* '())     ; native roots of the stores whose
                                  ; gate a checkpoint holds closed,
                                  ; while the switch is on
(define-condition gate-order-error (error) ...)   ; lock, graph
(define-condition gate-passed-error (error) ...)  ; path, or files
(defun %tripwire-check (path))    ; signals GATE-PASSED-ERROR when
                                  ; PATH is under a root in
                                  ; *TRIPWIRE-ROOTS* and held
(defun %gate-order-locks (graph)) ; the store's locks a thread may
                                  ; not hold when it enters the gate
(defun %held-fingerprint (location &key except))
;; => a list of (relative-name length crc32c-of-data-extents),
;; sorted; EXCEPT is a list of relative names
```

- **The order check.** With the switch on, on SBCL, a thread that
  enters a gate it is not past signals `gate-order-error` when it
  holds any of `%gate-order-locks`: the manager's lock (its
  `tried-lock-mutex`), the `schema-lock` of the graph's schema, and
  the graph's `views-lock`, `watermark-lock`, `txn-lock`
  and, on a peer, `lamport-lock`, `peer-conflicts-lock`,
  `peer-rejections-lock`, `field-stamps-lock`, `node-origins-lock`,
  `disclosures-lock` (each where the slot is bound;
  `sb-thread:holding-mutex-p`). It runs whether or not a checkpoint is
  under way, so every suite checks every gated path.
- **The writers' check.** `(when *tripwire-roots* (%tripwire-check
  (m-path mf)))` at the head of the three `:around` methods of
  `set-byte`, `set-word` and `set-bytes`, of `serialize-uint64`'s
  method on a mapped file, and of `extend-mapped-file`; and
  `%tripwire-check` on the destination in the whole-file writers that
  tasks 5 and 6 gate (`%atomic-cl-store`, `replace-peer-file`,
  `append-to-peer-log`, the writers of the lamport, cursor and ack
  files, `write-store-migration-record`).
- **The switch.** `graph-db/test-scratch` depends on `graph-db/core`
  on every system (today on Windows alone), and `tests/scratch.lisp`
  sets `graph-db::*gate-tripwire*` to T when it is loaded, so every
  test system runs with it on. `graph-db/perf-test`'s first file sets
  it back to NIL: a bench measures the engine as a consumer runs it.

- [ ] **Step 1: the failing tests:**
  - `tripwire-order-names-the-lock`: with the manager's lock held and
    the switch on, `with-store-gate` signals `gate-order-error` whose
    lock is the manager's; with the switch off it does not.
  - `tripwire-order-allows-reentry`: gate, then the manager's lock,
    then the gate again: no error.
  - `tripwire-catches-a-mapped-write`: with a store's root in
    `*tripwire-roots*`, `set-byte`, `set-word`, `set-bytes` and
    `serialize-uint64` on its `heap.dat` each signal
    `gate-passed-error` naming the file, and the same calls on another
    store's file do not.
  - `tripwire-leaves-the-log-alone`: a path under `tx/` of that root
    does not signal.
  - `fingerprint-sees-a-change`: of a closed store's files, the
    fingerprint is `equal` to itself taken again; after one octet of
    `heap.dat` changes, after a file is added, and after a file grows
    by a hole, it is not.
  - `tripwire-is-on-in-the-suites`: `*gate-tripwire*` is T. And in
    `tests/perf/`, a check in `run-perf`'s start that it is NIL.
- [ ] **Step 2:** run; expected: undefined names.
- [ ] **Step 3:** implement. `%tripwire-check` compares the path's
  head with each root and passes a path whose next name is in
  `*unheld-names*`.
- [ ] **Step 4:** `store-gate-suite` passes. Then, since the order
  check is now on everywhere and no writer is gated yet: nothing else
  changes. Run `store-flush-suite` and `open-hygiene-suite`: green.
- [ ] **Step 5:** commit.

### Task 4: The gate before the manager's lock

**Files:** `transactions.lisp`, `transaction-streaming.lisp`,
`peer-streaming.lisp`, `graph-class.lisp`, `count-index.lisp`,
`segment.lisp`, `tests/store-gate-tests.lisp`.

Each site enters the gate and then takes the lock; none enters it
under the lock.

| Site (audit row) | Change |
|---|---|
| `%commit` (A1 to A6) | `with-commit-lock`'s form is wrapped in the gate when the transaction has writes, or is a peer's re-homed op: the test `%commit` already makes for its record. A transaction with neither does not enter |
| `call-with-transaction`, the attempt under the manager's lock | the gate, then the lock |
| `apply-received-record` (A8) | the gate, then the lock |
| `with-pull-lock` (B1 to B3) | the gate, then `with-transaction-manager-lock` |
| `call-with-commits-held-off` (F1, F2, G1, G2, G4, G5, G7 to G9) | the gate, then the lock |
| `%count-refresh`'s repair (R2) | the gate, then the lock |
| `regenerate-vector-segments`, `reset-vector-segment` (G10, G11) | the gate, then the lock |
| `prepare-count-pass` | an apply without writes records nothing in `count-journal.dat`, and does not make the file |

- [ ] **Step 1: the failing tests.** A helper
  `(%sg-held-p graph thunk)` closes GRAPH's gate, runs THUNK in a
  thread, and answers whether it was still running after 0.3 s, then
  opens the gate and joins it. With it:
  - `gate-holds-a-commit`, `-a-slave-apply`, `-a-pull` (a device's
    writer thread fed one node through a stub, as
    `tests/peer-feed-tests.lisp` does), `-an-index-build`
    (`ensure-index`), `-a-view-rebuild` (`regenerate-view`),
    `-a-count-rebuild` (a lookup on stale counts),
    `-a-segment-reset`: each is held.
  - `gate-lets-a-reading-transaction-commit`: a `with-transaction`
    that reads one node returns while the gate is closed, and the
    store's mark has moved. Its twin on a store with a count
    declaration: the same, and `count-journal.dat` is octet for octet
    as it was (and is not made by a reading commit on a fresh store).
  - Each "held" test has its twin on a memory graph where the path
    exists there (a commit, an index build, a view rebuild, a segment
    reset).
  - `gate-lets-a-snapshot-read`: `map-vertices` outside a transaction
    returns while the gate is closed.
  - `commit-waits-inside-its-deadline`: a commit under
    `sb-sys:with-deadline` of 0.2 s at a closed gate is cut by it, the
    gate's count is 0, and the store commits after the open.
- [ ] **Step 2:** run; expected: the "held" tests fail (nothing is
  held), the two "lets" tests pass.
- [ ] **Step 3:** make the table's changes.
- [ ] **Step 4:** `store-gate-suite`; then the suites that take these
  paths, each green with the order check on: `store-flush-suite`,
  `open-hygiene-suite`, `commit-feed-suite`, `peer-feed-suite`,
  `peer-recovery-suite`, `count-journal-suite` (its kill tests are the
  guard for the count journal's change), `memory-graph-suite`,
  `memory-log-suite`, `detach-suite`. A
  `gate-order-error` from any of them names a path this table missed:
  add it here, with a line in the plan's "Built" section.
- [ ] **Step 5:** CHANGELOG (Unreleased, Added: the gate); commit.

### Task 5: The writers that hold no manager lock

**Files:** the files of the table; `tests/store-gate-tests.lisp`.

The rule: the gate goes around the whole function named, outside the
lock of the structure it takes. Where a caller already holds that
lock, the gate moves out to the caller.

| Writer (audit row) | Gate |
|---|---|
| `instantiate-node-type`, `%ensure-type-in-store`, `update-schema` (E1, E2) | before each takes the schema's lock: every caller of `save-schema` holds it |
| `save-views`, `delete-view`; `install-view`'s first save (F1, F3, F4) | whole; `install-view` enters before its first `get-view-table-for-class` |
| `rebuild-secondary-indexes`, `rebuild-unique-indexes`, `drop-unique-indexes` (G3, G6) | whole |
| `rebuild-vector-segment`, `presize-vector-segment` (G10, G13) | whole |
| `rebuild-vector-segment-batched` (G12) | each batch |
| `gc-heap` (H1) | each run of at most 1,024 frees |
| `compact-vertices`, `compact-edges` (H2, H3) | whole |
| `recreate-graph` (K1) | each batch of applies; `replay`'s delete of `migrations.sexp` |
| `migrate-store`, `stamp-store-migration-record` (L1) | around each write of the record: the writer takes a location, and the open's own calls come before the store is open |
| `peer-observe-lamport`, `record-peer-rejection`, `resolve-peer-conflict`, `clear-resolved-peer-conflicts`, `clear-peer-rejections` (A9, D1) | whole |
| `persist-peer-pull-cursor`, `persist-peer-push-ack`, the delete of `resync-needed.dat` in `peer-sync` (B4 to B6) | whole |
| `set-store-recovery-policy` (M1) | none: written to `policy.dat.tmp`, flushed, renamed |
| `write-disclosure` (C1) | none: flushed (`.tmp`, fsync, rename, directory fsync), and `"disclosed"` joins `*unheld-names*` |

- [ ] **Step 1: the failing tests.** `gate-holds-<writer>` for each
  row that says whole, before, around or each, with `%sg-held-p`, and
  its twin on a memory graph for the schema, the views, the segment
  rows and the peer rows; for a row "each",
  also that a close returns while the writer is between two pieces
  (the writer is given 5,000 pieces of work and the close returns
  before it ends). `policy-is-replaced-whole`: no moment of a
  concurrent reader loop sees a short `policy.dat`.
  `disclosure-is-flushed`: `with-flushes-recorded` sees the file and
  its directory. `close-does-not-walk-disclosed`: `%held-files` of a
  hub's store lists nothing under `disclosed/`.
- [ ] **Step 2:** run; expected: each fails.
- [ ] **Step 3:** make the changes.
- [ ] **Step 4:** `store-gate-suite`, and each suite of task 4's step
  4 again, plus `memory-graph-suite`, `store-files-suite`,
  `runtime-schema-suite` and `peer-disclosure`'s suite: green, no
  `gate-order-error`.
- [ ] **Step 5:** commit.

### Task 6: No read grows the type index

**Files:** `type-index.lisp`, `tests/store-gate-tests.lisp`.

- `get-type-index-list` for a type id at or past the table's capacity
  answers an empty index list that is not cached and extends nothing.
  `type-index-push` and the other writers keep `%ti-list`, which
  grows.

- [ ] **Step 1: the failing tests:**
  `scan-of-an-unknown-type-leaves-the-file`: `vertex-index.dat`'s
  length is the same before and after `map-vertices` for a type whose
  id is past the table, and the scan visits nothing;
  `a-write-past-the-table-is-seen-by-a-later-scan`: a node of such a
  type is made, and the scan then visits it;
  `gate-lets-a-scan-past-the-table`: such a scan returns while the
  gate is closed.
- [ ] **Step 2:** run; expected: the first and third fail.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** `store-gate-suite`, `type-id-width-suite`, and the
  suite that holds the type index's tests: green.
- [ ] **Step 5:** CHANGELOG (Changed); commit.

### Task 7: `checkpoint-graph`

**Files:** create `checkpoint.lisp`, `tests/checkpoint-tests.lisp`;
modify `graph.lisp`, `graph-class.lisp`, `posix.lisp`, `win32.lisp`,
`conditions.lisp`, `package.lisp`, `graph-db.asd`.

**Interfaces, produced:**

```lisp
(defun checkpoint-graph (graph))       ; => the id; exported
(defun graph-checkpoint-id (graph))    ; the whole one's id, or NIL;
                                       ; a slot, set by the open and
                                       ; by CHECKPOINT-GRAPH; exported
(defun %checkpoint-directory (location id &key tmp)) ; a pathname:
  ;; checkpoints/<16 hex digits>/ or .../<16 hex>.tmp/
(defun %whole-checkpoint-ids (location)) ; ids, the highest first
(defun %sweep-checkpoints (location))  ; deletes *.tmp; => the
                                       ; highest whole id or NIL
(defun %held-octets (location))        ; octets of data in held files
(defun %volume-room (path))            ; posix.lisp: statvfs;
                                       ; win32.lisp: %DISK-ROOM
(defmethod checkpoint-graph ((graph memory-graph-mixin)))
  ;; CHECKPOINT-MEMORY-GRAPH, => the image's position (task 9)
(defvar *checkpoint-cut* nil)          ; tests: a function called
                                       ; with a step's number
```

`checkpoint-graph`, with the store's `checkpoint-lock` held
throughout, by the design's section 5:

1. The thread holds the manager's lock: `checkpoint-inside-write-
   error`. The manager is not accepting (a closed store, a shadow
   being loaded): `store-not-accepting-error`. The store keeps no
   commit log (one made under `*commits-to-files-p*`): an `error` that
   says so. `check-store-not-stopped`; a log in doubt signals the same
   error. `%volume-room`, when it answers, must be at least
   `%held-octets` and a tenth more, or `disk-room-low-error`.
2. `close-store-gate`.
3. `commit-log-flush`.
4. If the gate's `passes` is what it was at the last checkpoint of
   this open, open the gate and return `graph-checkpoint-id`. Else
   read the mark, under the `watermark-lock`; delete a `<id>.tmp/`
   left there; copy each of `%held-files` but `transaction-id.dat`
   and names that end in `.tmp` with `%copy-file-sparse` into
   `<id>.tmp/`; write the mark into the copy's `transaction-id.dat`.
   With the tripwire on: the store's root is in `*tripwire-roots*`
   for the copy's time, and `%held-fingerprint` (but
   `transaction-id.dat`, `policy.dat` and `.tmp` names) is taken
   before and after; a difference signals `gate-passed-error` with
   the names.
5. Open the gate: on every way out of steps 2 to 4.
6. `check-store-not-stopped` and the log's doubt again;
   `flush-store-files` on `<id>.tmp/`.
7. Rename to `<id>/`; flush `checkpoints/`, and the store's directory
   when `checkpoints/` was made here. When `<id>/` is there already
   (the last one's id): it is renamed to `<id>.old/` first and deleted
   after.
8. Set the slot and the `passes` it was taken at; delete the whole
   checkpoints below it; flush `checkpoints/`;
   `commit-log-retire-soon`.

A failure after step 2 deletes `<id>.tmp/` and signals what failed.
`*checkpoint-cut*`, when set, is called after each step with its
number; a test's function leaves by `throw`, as a kill would.

`%volume-room` in `posix.lisp`: `statvfs` through CFFI, `f_frsize`
times `f_bavail`; Linux reads them at octets 8 and 32 (each 8 octets),
macOS at 8 (8 octets) and 24 (4 octets; from memory of the header:
CI's macOS lane runs `volume-room-is-near-df`); another system answers
NIL. In `win32.lisp` it calls `%disk-room`.

`%sweep-checkpoints`: deletes each `*.tmp/`; renames an `<id>.old/`
back when there is no `<id>/`, and deletes it otherwise; deletes every
whole checkpoint below the highest; flushes `checkpoints/`.

The open (`%open-graph-1` and the memory graph's): `%sweep-checkpoints`
and the slot, as soon as the graph object is there and before its log
is opened: `retire-log-at-open` must find the id, on a recovering open
too. `close-graph`'s `:around` takes the `checkpoint-lock` first.

- [ ] **Step 1: the failing tests** (`checkpoint-suite`). A helper
  `(%ck-open-copy graph id)` copies `checkpoints/<id>/` to a scratch
  directory, writes a marker there (`%write-marker`), opens it with
  `:if-not-closed :recover` under another name and system directory
  copy, and answers the graph.
  - `checkpoint-holds-the-commits-up-to-its-id`: 200 commits, a
    checkpoint, 50 more; the opened copy holds the first 200 nodes
    with their last values and none of the 50; its mark is the id.
  - `checkpoint-holds-unsynced-pages`: the same right after the
    commits, with every held file of the copy compared octet for
    octet with the store's, holes included, but the mark's file.
  - `checkpoint-leaves-out-what-it-should`: no `tx/`, `txn-log/`,
    `checkpoints/`, `.dirty` in it; on a hub no `disclosed/`.
  - `checkpoint-keeps-one`: after a second, the first is gone.
  - `checkpoint-of-an-idle-store-is-the-last`: same id, the
    directory's files untouched (their modification times).
  - `checkpoint-is-flushed-before-its-rename`: by
    `with-flushes-recorded` and an order of events: each copied file,
    each directory, then the rename, then `checkpoints/`.
  - `checkpoint-cut-at-each-step`: for each step 2 to 8, a cut there;
    the gate is open, a commit goes through, an open afterwards finds
    the checkpoint it should (none or the one before for 2 to 6, the
    new one for 7 and 8), one directory in `checkpoints/` and no
    more. The same with the last one's id (writers without a record
    between the two): a cut between the two renames leaves the old
    one, put back by the open.
  - `checkpoint-after-an-unlogged-change-is-new`: after `ensure-index`
    alone, a checkpoint has the same id and holds the index.
  - `checkpoint-under-the-manager-lock-signals`,
    `checkpoint-of-a-closed-store-refuses`,
    `checkpoint-without-a-log-refuses`.
  - `checkpoint-of-a-stopped-store-refuses`,
    `checkpoint-of-a-store-that-stops-fails` (the store is stopped by
    `*checkpoint-cut*` at step 4), `checkpoint-without-room-refuses`
    (`%volume-room` swapped), and `commits-do-not-ask-volume-room`
    (a commit with `%volume-room` swapped for a function that signals
    goes through).
  - `checkpoint-with-readers`: 4 threads read in `with-transaction`
    while a checkpoint of a store of 20,000 nodes runs with a sleep of
    0.5 s at step 4; each completes at least one read during it.
  - `checkpoint-fingerprint-catches-a-writer`: with a raw
    `set-byte` on `heap.dat` from `*checkpoint-cut*` at step 4 and the
    writers' check switched off for it, `gate-passed-error`.
  - `open-sweeps-tmp-checkpoints`, `open-reads-the-checkpoint-id`,
    `close-waits-for-a-checkpoint`.
  - `volume-room-is-near-df`: within a tenth of `df -k`'s available
    column for the scratch directory (Linux and macOS; skipped
    elsewhere).
- [ ] **Step 2:** run; expected: undefined names.
- [ ] **Step 3:** implement `checkpoint.lisp`, the open's sweep, the
  close's lock, `%volume-room` and its Windows twin, the exports.
- [ ] **Step 4:** `checkpoint-suite`, `store-gate-suite`,
  `store-flush-suite`, `open-hygiene-suite`, `store-files-suite`,
  and the suite of `migrate-graph` (an open leaves a store's files as
  they were: it must not make `checkpoints/`): green.
- [ ] **Step 5:** CHANGELOG (Added); commit.

### Task 8: The log is kept above a checkpoint

**Files:** `transactions.lisp`, `tests/checkpoint-tests.lisp`.

- `log-retire-floor`: where it answers a mark, the mark is no higher
  than `graph-checkpoint-id` when there is one. Where it answers NIL
  it still does.

- [ ] **Step 1: the failing tests**, on stores with `:log-keep-size 0`
  and a small `*log-segment-size*` (`%tl-with`):
  - `log-is-kept-above-a-checkpoint`: a checkpoint, then commits
    across five segments, then `retire-log`: every record above the
    id can still be read from the log.
  - `log-below-a-checkpoint-goes`: the segments wholly at or below
    the id are gone after `retire-log`.
  - `open-keeps-the-log-above-a-checkpoint`: a close and an open of a
    plain store leave those records (today an open leaves a plain
    store's log empty); and its twin, a copy of the open store opened
    with `:if-not-closed :recover`.
  - `a-newer-checkpoint-lets-the-log-go`.
  - the same first test for a master, a hub and a device (the
    device's floor is also its hub's acknowledgement).
- [ ] **Step 2:** run; expected: the "kept" tests fail.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** `checkpoint-suite`, `recovered-log-suite`,
  `commit-feed-suite`, and the suite of the log's retirement: green.
- [ ] **Step 5:** CHANGELOG; commit.

### Task 9: Whole-directory copies; a memory graph's other files

**Files:** `shadow-store.lisp`, `graph.lisp`, `store-flush.lisp`,
`memory-graph.lisp`, `peer-streaming.lisp`,
`tests/checkpoint-tests.lisp`.

**Interfaces, produced:**

```lisp
(defun %copy-directory-tree (source destination &key except flush))
;; EXCEPT: names at the top of SOURCE to leave out.  FLUSH: flush
;; every file and directory of the copy, and DESTINATION's parent.
(defun flush-directory-tree (location)) ; store-flush.lisp: every
                                        ; file, tx/ included
```

- The shadow's copy and the migration's way back pass
  `:except '("checkpoints") :flush t`. The tests that copy an open
  store pass neither.
- `%write-memory-checkpoint` closes the gate, then takes the
  manager's lock. After the image it copies every held file but
  `graph.img` and `.tmp` names to `checkpoints/<position, 16
  hex>.tmp/`, flushes, renames, deletes the ones before (task 7's
  steps 4 and 6 to 8, the same functions). A caller that holds the
  manager's lock or is past the gate gets `checkpoint-inside-write-
  error`; each engine caller is read for that first.
- `checkpoint-graph`'s method for a memory graph.
- `compact-device` leaves no `checkpoints/`, on disk and in memory.

- [ ] **Step 1: the failing tests:**
  `shadow-copy-leaves-checkpoints-out`,
  `migration-backup-leaves-checkpoints-out`,
  `shadow-copy-is-flushed` and `migration-backup-is-flushed`
  (`with-flushes-recorded`: a file under `tx/`, each directory, the
  parent), `copy-of-an-open-store-keeps-checkpoints` (the tests' use);
  `memory-checkpoint-copies-its-other-files` (the schema, a vector
  segment, and on a memory device the peer files, each equal to the
  store's), `memory-checkpoint-keeps-one`,
  `memory-close-takes-one`, `memory-close-of-a-hub-in-session`
  (a close while a stubbed device session writes a rejection and the
  Lamport counter in a loop: the close returns and its checkpoint is
  whole), `checkpoint-graph-of-a-memory-graph`,
  `compact-device-leaves-no-checkpoint` (both backends).
- [ ] **Step 2:** run; expected: each fails.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** `checkpoint-suite`, `memory-graph-suite`,
  `memory-log-suite`, `detach-suite`, `peer-recovery-suite`, and the
  shadow store's suite: green.
- [ ] **Step 5:** CHANGELOG; commit.

### Task 10: Checkpoints under every kind of write; the numbers

**Files:** `tests/checkpoint-tests.lisp` (the stress test, in
`graph-db/stress-test` if it runs over a minute),
`tests/perf/checkpoint-bench.lisp`, `tests/perf/checkpoint-bench.sh`.

- [ ] **Step 1: the stress test,**
  `checkpoints-under-every-writer`: for 30 s, with the tripwire on,
  one thread takes checkpoints in a loop while others run, each in a
  loop: commits that create, update and delete; commits to a type
  with a declared index, a unique, a count, a view, a spatial slot
  and a vector slot; `ensure-index` and `undef-index`; a view's
  regeneration; `gc-heap`; `compact-vertices`; `save-schema` through
  a new run-time type; reading transactions; snapshot scans. Each
  commit's thread records its id and what it wrote. After each
  checkpoint the copy is opened (`%ck-open-copy`) and holds exactly
  what the commits at or below its id wrote. No `gate-passed-error`,
  no `gate-order-error`. A second form of it on a hub with a stubbed
  device session and on a device with a stubbed hub.
- [ ] **Step 2:** run it; a failure names a writer: gate it (tasks 4
  and 5's rule), add its `gate-holds-` test, and note it in "Built".
- [ ] **Step 3: the bench.** `checkpoint-bench.sh CHECKOUT` prints,
  for a store of 500,000 small nodes: `held` (steps 2 to 5), `whole`
  (steps 1 to 8), and `commits-meanwhile`, how many reading
  transactions completed during `held`.
- [ ] **Step 4: the numbers after,** with the tripwire off (step 3
  of task 3 sees to `run-perf`; the standalone benches never load the
  tests' system), by turns with task 1's tree,
  three rounds, on the development host: `bench-commit-writers`,
  `close-flush-bench`, the memory graph's close. Then the same three,
  and `checkpoint-bench`, on the production host's data volume, by
  unit 1's method (a bundle in my home there, a scratch directory on
  the data volume, both removed at the end). Post the tables on
  #10119. A commit rate more than 2% lower, or a memory graph's close
  more than a tenth slower, goes to Kevin with the numbers before the
  handoff.
- [ ] **Step 5:** commit.

### Task 11: The manual, the figures, the handoff

- [ ] **Step 1:** `docs/vivace-graph-v3-doc.org`: `checkpoint-graph`
  and `graph-checkpoint-id` in the backup and recovery chapter and
  the API reference; the gate in the transactions chapter (who waits
  during a checkpoint: writers, and a count lookup that rebuilds; who
  does not); that nothing restores from a checkpoint yet.
  `docs/architecture.md`: `checkpoints/` in the directory's table;
  the gate in the threads-and-locks figure and in the commit path's
  (the `diagrams` skill; render and look). `docs/codebase-notes.md`:
  the rule for a new writer of a store's file. `CLAUDE.md`: the file
  counts, the gate's rule and the tripwire among the engine traps.
  `tests/README.md`: the tripwire.
- [ ] **Step 2:** `tests/coverage.sh` on the suites this unit touched,
  `tests/coverage-report.py changed DIR experiment`; each line it
  lists gets a test or a reason.
- [ ] **Step 3:** each fix's test seen to fail with the fix removed:
  every row of tasks 4 and 5, each step of task 7, task 8's floor,
  task 9's arguments.
- [ ] **Step 4:** the "Built" section of this plan; `Ready for
  review:` on #10119; the handoff, with what was not run (Windows:
  the copy reads files that are mapped, and `tests/windows.sh` on
  `checkpoint-suite` and `store-gate-suite` is owed; ECL; CCL; the
  whole main suite).

---

## Built (2027-01-01)

The commits on `checkpoints-2-10119` above the plan's two: one a
task, three fixes that later tasks found, one of tests that the
coverage asked for, one of the documentation. The tasks are as written
above but where this section says otherwise.

### Where the build differs from the plan

1. **The gate is fair to writers** (task 2's gate, found in task 9).
   A closer that came straight back closed the gate before the
   writers it had let go could wake: `memory-log-suite` hung on four
   threads committing under a loop of a memory hub's checkpoints. The
   gate counts the writers that wait, and a close waits until each of
   those has passed or given up.
2. **A writer wakes a closer only when there is one** (task 2's gate,
   found by task 10's numbers). Every writer that left woke the
   closers' condition, a system call: 1.9 µs a pass of an open gate,
   0.25 µs after.
3. **The log is also kept above a checkpoint that is being taken**
   (task 8). The plan set `graph-checkpoint-id` at step 8; on a
   store's first checkpoint the log's thread could let go of records
   written between the gate's opening and that step.
4. **The perf system does not switch the tripwire off at load** (task
   3): the test system loads it. Its four entry points run under
   `with-gate-tripwire-off`.
5. **The batched segment rebuild enters the gate for each vector**,
   not for each batch (task 5): the sweep hands it nodes one by one.
6. **One existing test changed** (task 5):
   `a-close-writes-what-was-recorded-while-it-waited`
   (`tests/peer-recovery-tests.lisp`) took a peer's lock by hand and
   then called a writer. It enters the gate first now; its assertions
   are as they were. No engine path takes that order.
7. **`checkpoint-memory-graph` from inside a write of the same store
   signals** `checkpoint-inside-write-error` (task 9), where the
   recursive lock let it through. No repository checked out here
   calls it but the engine and its tests.
8. **A checkpoint of the last one's id that fails between its two
   renames puts the old one back** (task 7), for an error as for a
   kill.
9. **The peer log's handler lets the tripwire's error through**
   (`log-peer-changes`): it took it for a failed write.
10. **The tests open a checkpoint after closing the store**, under the
    store's own name; the stress test copies each checkpoint aside as
    it is taken and opens the copies once its threads have ended.
11. **`%sg-held-p` goes by the gate's count of who waits**, not by
    0.3 s: under coverage a slow writer had read as held.
12. **A view declared before `make-graph` is not installed until the
    store's next open** (#10126, commented): the view tests make,
    close and open.

### What the review of the whole branch found

One fresh reviewer read the engine's diff and ran two scripts. No
critical finding; all of this is fixed on the branch, each with a test
that failed first:

- a checkpoint, or a close, asked for from inside a write while
  another thread's checkpoint held the checkpoint lock hung, where the
  manual said it signals: the check came after the lock;
- a whole directory of a higher id (files put back by hand, another
  store's) made a checkpoint delete the one it had just taken;
- the log's floor read its two slots in an order that could miss a
  store's first checkpoint as it came into place;
- a leftover `<id>.old` made every later checkpoint of that id fail;
  the store's directory was flushed only by the call that made
  `checkpoints/`; a pipe in the store's directory hung a checkpoint;
  two writes of the migration record in a migrating open entered no
  gate;
- `%sg-held-p` let a writer pass that wrote and then came to the gate,
  and the test of unflushed pages compared two reads by extents.

Not done, and why: the reviewer's "an open drops a checkpoint whose id
is above the mark". After a power loss the live mark can be behind the
checkpoint's own, and that is the checkpoint a restore needs: what an
open trusts is unit 3's.

Left as they are, each in the handoff: `shadow-store` flushes its copy
before it reopens the live store, so the store is closed for the flush
too (not measured); a memory graph's close can fail on the copy of its
other files after the image is written, and readers wait for that
copy; on a Lisp but SBCL an interrupt can leak a count of the gate and
a thread that holds the manager's lock is not refused; a closer that
closes the gate twice waits for itself.

For unit 3 (#10120): a memory graph whose image is written and whose
side copy is not has an image position above its checkpoint's id; an
older engine that opens the store knows no `checkpoints/` and lets its
log go; a checkpoint holds no empty directory and a link's target, not
the link; `policy.dat` changed without a pass of the gate leaves the
last checkpoint standing with the old policy.

### The numbers

On #10119, two comments (before, after). The commit rate by 1, 4 and
16 writers is unchanged beyond its spread on both hosts, and a memory
graph's close is not slower. On the production host a checkpoint of a
store of 186 MiB held writers 0.16 s, took 0.21 to 0.45 s in all, and
3,400 to 3,750 reading transactions finished meanwhile. **Two lines
are above the plan's 2% there** and are Kevin's to rule on: 12,288
commits that each create an indexed vertex (3.42 s to 3.65 s) and one
open and close (0.135 s to 0.145 s). The same tree measured a day
apart on that host differs by as much, the gate costs a commit 0.25
µs, and the committing thread's CPU time on the development host does
not differ.

**A second run there, on Kevin's word** (six rounds, the order of the
trees swapped every other round, the branch's tip): the two lines did
not move again (+0.2% each; the tree before alone ranged from 3.46 to
3.66 s). The committing thread's CPU time for 4,000 creating commits
is the same (-0.1%). A steady open and close of a warm store costs
about 1.5 ms more CPU (18.3 ms to 19.8 ms), in every round; which
change costs it was not found by reading. The writers' rates read 0.6%
to 2.5% lower in five rows and 4.2% in one whose own spread is 17%:
about 1% or less to a commit, not resolved further. The tables are on
#10119.

### What the tests show, and what they do not

- `store-gate-suite` 362 checks, `checkpoint-suite` about 2,700 (the
  count moves with the stress test's length), and twenty neighbouring
  suites, each green with the tripwire on.
- **Seen to fail with the fix removed** (three runs, each of many
  changes at once, read by the failing check): every gate of tasks 4
  and 5 but three, task 6's read, the tripwire's four checks in
  `mmap.lisp`, every step of task 7 that a test names, task 8's
  floor, task 9's arguments, a memory graph's side copy, its open's
  sweep and a memory device's compaction. The close's wait for a
  checkpoint was removed alone: the close and the checkpoint then
  collide and the run ends.
- **No test of its own:** the gate at `peer-sync`'s delete of
  `resync-needed.dat` (one image cannot hold a hub and its device);
  the gates at a migrating open's two writes of the record and at
  `migrate-store`'s last write of a run under way; `compact-edges`'
  own gate, which its commits' gate hides (with that one removed it is
  still held).
- **Changed lines that no test runs** (`tests/coverage.sh` on sixteen
  suites, `coverage-report.py changed`), each with its reason: the
  `log:debug` of a freed pointer in `gc-heap`; a file system without
  SEEK_DATA and a file that shrinks while it is read, in
  `%fingerprint-file`; `%copy-directory-tree`'s refusal of a
  self-copy, which was there and is only moved; `%segment-graph` and
  `%gate-order-locks` for a graph without the slot; `peer-sync`'s
  delete, above; `win32.lisp`, not loaded here.

### Not run

Windows (#10127: the copy reads files that the process has mapped,
renames directories and deletes a tree while the store is open), ECL,
CCL, macOS (`%volume-room`'s places in `struct statvfs` there are from
the header's text; CI's macOS lane runs `volume-room-is-near-df`), and
the whole main suite (CI's at the push).
