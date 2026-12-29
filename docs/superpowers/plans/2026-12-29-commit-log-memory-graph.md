# A Memory Graph's Journal Is the Commit Log: Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** approved by Kevin on 2026-12-29 with its nine choices
("Build unit 4 as planned"), and built in the session on
`commit-log-memory-10079` the same day. How it came out differs in
places: `docs/commit-steps.md` describes the code, and the handoff on
#10079 lists each decision taken on the way. The largest: a memory
device's compaction deletes its segments from task 3 on, since a test
of the suite needed it there; the checkpoint's power-loss test
compares the feed up to the flushed id with the whole feed at each
image, in the process, where this plan had a copy cut at the flushed
position; the faults by role are one test of an error in the apply
beside the kill rounds, not every step under every fault. The
Windows run (task 6, step 6) was made on 2026-12-29 at 039774a, once
Kevin had the branch pushed to the forge: nine suites, the pair runs
and 123 kill rounds, all green (#10079). The
review of the whole branch found what no task had: a checkpoint's new
segment that is made on the disk and not taken up, after which commits
went where no open reads them. A roll that fails is now owed to the
next append (`commit-log.lisp`, `roll-owed`).

**Goal:** A memory graph records each commit in the store's one commit
log, its image says which records it holds, and an open applies the
records above that and nothing else (GH #10079, unit 4 of #10085).

**Architecture:** A memory graph stops overriding `uses-commit-log-p`,
so its commit is the one a store on disk has had since unit 2: an
append, the apply, a wait for the flush. What differs is where a replay
starts and when segments go: both go by the position of the image on
the disk, kept in a slot, where a store on disk goes by its mark. The
checkpoint flushes the log, writes the image, begins a segment and
retires the ones before it. The `.txn` path stays for a store made
under `*commits-to-files-p*`, which is how the tests make an older
engine's store until unit 5.

**Tech Stack:** Common Lisp (SBCL; CCL and ECL arms kept),
bordeaux-threads, cl-store, FiveAM, Bash, TLA+.

**Spec:** `docs/superpowers/specs/2026-12-24-durable-commit-log-design.md`,
sections 4, 6, 8 and 11 (tests 1 to 4), and section 14, point 13. The
model is `docs/tla/Commit.tla`; `docs/tla/README.md` has its cases. The
steps as they are today: `docs/commit-steps.md`.

## What the model found

`Commit.tla` now has a memory graph: places that go with the process,
an image, a checkpoint, the retiring of records, and a power loss that
the store is opened after. Four rules came out of it, each with a case
that fails without it (`docs/tla/README.md`):

1. **An open applies the records above the image's position, not above
   the mark.** A memory graph keeps the mark's file; after a kill it
   names commits the process took with it, and a replay by it applies
   nothing.
2. **A checkpoint flushes the log before it writes the image.** Or the
   image holds a commit that a power loss takes from the log: the
   device shows it and never pushes it.
3. **An open puts the mark at the image's position at least.** After a
   power loss the mark can be an older one; once the image's records
   are retired, an id would be given a second time.
4. **Records go by the image that is on the disk**, not by what the
   session applied. Or a close without its checkpoint retires records
   that no image holds.

And one for #10046, which is not built: an image must say when a view
was set aside, or an open brings the view back with rows missing.

It does not cover: what a device pulled (applied without a record, as
now), an older engine's `.txn` files, an image that cannot be written,
a checkpoint of a store that has stopped (choice 4 forbids it), and
segments as such: the model retires records, any of them at or below
the image's position.

## Choices to check

Mine, for Kevin to confirm or change. Each is also in the spec's
section 8 and section 14, point 13.

1. **The image's format does not change.** Both formats have carried
   `highest-tx-id` since they were made, read and thrown away; it is
   the position. An image that an engine before this one wrote is read
   the same way.
2. **A memory graph is `:flushed` by default**, as a store on disk;
   `make-memory-graph` and `open-memory-graph` take `:durability`.
   Today its commit flushes nothing, so each commit gets slower by a
   flush; task 1 measures the three levels. No store in use is a
   memory graph today (task 1's audit: the field device has run its
   own SQLite peer since mine-action#294), so what this costs is
   test time, here and in cl-llm.
3. **A checkpoint begins a new segment** (a store that feeds nobody),
   so the segments before it go at once. Without it up to 64 MiB of
   records that the image holds stay, and every open reads them
   through. Not from the model.
4. **A store that has stopped writes no image.** Its close logs that
   and leaves the files; `checkpoint-memory-graph` signals
   `store-not-accepting-error`. The cost: what a device pulled since
   its last image is pulled again, as after a kill.
5. **An older engine's `.txn` files are replayed above the image's
   position, before the log, and the next checkpoint deletes them.**
   Today every such file is replayed whatever the image says; with
   newer records in a log beside them, that puts an old value over a
   new one (#10027's shape).
6. **The stamp that makes an older engine refuse a memory graph stays
   in unit 5**, where the spec's section 9 has it. Until then an older
   engine that opens a memory graph after a kill of this one reads the
   image and never the log, without a word. The other way: change both
   image versions here. That covers a store once this engine has
   written an image, not one killed before its first checkpoint, and
   unit 5 would still need the rest.
7. **A memory peer retires no segment until unit 5**, as a peer on
   disk. Its log then grows from its last compaction on, and each
   open reads it through, where today an open reads no replication
   log. Task 1 measures an open against the log's size.
8. **`compact-device` on a memory device deletes its segments**, the
   oldest first, as it deletes the replication logs today: every op is
   pushed by then.
9. **The files' commit path is not removed here.** It is the only way
   the tests have to make an older engine's store; unit 5 decides
   what goes.

## Global Constraints

- Branch `commit-log-memory-10079`, in
  `.worktrees/commit-log-memory-10079`; one commit a task; no push. An
  image started there registers the worktree first (CLAUDE.md, "A
  worktree loads the main checkout's code").
- No format changes: the log's (`VGLOG001`, record kinds 1 and 2), the
  image's (native v9, cl-store version 6), the wire.
- A segment is 64 MiB (`*log-segment-size*`); `*log-flush-interval*`
  is 0.005 s; the default level is `:flushed`.
- Lisp: spaces only, 80 columns, terse comments that point here or to
  the spec. No host names in any file, message or issue.
- A function added to `posix.lisp` needs its twin in `win32.lisp`.
  Nothing renames or deletes a file that a stream or a descriptor has
  open; a store's files go with `%delete-file`.
- A test that swaps an engine function declaims it `notinline`. Test
  and helper names are new in `tests/`: this plan's helpers begin
  `%ml-`, its kill tests' variables `CK_`.
- No test is changed to pass. A test that went by a memory graph's
  `.txn` files either is about the files' path, and then makes its
  store under `*commits-to-files-p*`, or is about the journal, and
  then asserts the same of the log. The commit message says which,
  test by test.
- Each fix is seen to fail with its line removed before it is trusted.
- Run before each commit: `tests/run-suite.sh` on the suites the task
  names. The full suite is CI's.

## Review Focus

1. **A store an older engine wrote, killed, with `.txn` files below and
   above its image**: every commit is there once, and a file below the
   image is not replayed over a newer record. Test in task 3.
2. **A device killed between a pull and its checkpoint**: the pull's
   marker is still up after the log's replay, so the next sync is a
   full one. Test in task 3.
3. **A checkpoint beside commits that wait for their flush**: four
   writers at `:flushed` and a thread that checkpoints for a second;
   every commit returns, none with `commit-not-durable`. Test in task
   4.
4. **An image that cannot be written** (a full disk): the old image
   stays, no segment goes, the store goes on, and a kill after it
   opens whole. Test in task 4.
5. **Opens and closes with no commit between**: no pile of empty
   segments, and ten closes with `:snapshot-p nil` lose nothing. Test
   in task 3.

## Files

| File | For |
|---|---|
| `commit-log.lisp` | a new segment on request; retiring by a mark while open; deleting a closed log's segments |
| `graph-class.lisp` | `uses-commit-log-p`'s docstring |
| `transactions.lisp` | `replay-floor`, `log-retire-mark`, `open-store-log` by backend |
| `memory-graph.lisp` | the slot, the levels, the open, the checkpoint, the close |
| `peer-streaming.lisp` | `%compact-memory-device` |
| `tests/memory-log-tests.lisp` (new) | the open, the checkpoint, the levels |
| `tests/commit-log-tests.lisp` | task 2's three functions |
| `tests/acid/durability-tests.lisp`, `tests/recovered-log-tests.lisp`, `tests/peer-recovery-tests.lisp`, `tests/open-hygiene-tests.lisp`, `tests/memory-graph-tests.lisp`, `tests/applied-flag-tests.lisp`, and the others task 3 lists | moved, each by the rule above |
| `tests/commit-kill.lisp`, `tests/commit-kill.sh`, `tests/commit-steps-tests.lisp` | the kills and the faults for the memory roles |
| `tests/perf/memory-commit-rate.lisp` (new) | the before and the after |
| `docs/commit-steps.md`, `docs/memory-graph-design.md`, `docs/architecture.md`, `docs/vivace-graph-v3-doc.org`, `docs/perf-baselines.md`, `tests/README.md`, `CLAUDE.md`, `CHANGELOG.md` | |

---

### Task 1: Who depends on a memory graph's files, and the before

**Files:**
- Create: `tests/perf/memory-commit-rate.lisp`

- [x] **Step 1: The callers** (CLAUDE.md, "Audit the callers"), done
  with this plan on 2026-12-29: every branch of the repositories
  checked out on the development machine, and GitHub's code search,
  for `make-memory-graph`, `open-memory-graph`,
  `checkpoint-memory-graph`, `clear-memory-journal`,
  `transaction-files`, `retain-committed-transaction-p`, and any read
  of `tx/*.txn` or `tx/replication-*.log`. One caller: cl-llm's
  tests make a plain memory graph and read none of its files.
  mine-action's field device was a lazy memory peer until
  mine-action#294 (2026-10-07) and runs its own SQLite peer now.
  Outside these, a fork of the engine and nothing else.
- [x] **Step 2: The findings are on #10079.**
- [x] **Step 3: The bench.** `bench-memory-commit-writers`: 1, 4 and
  16 writers, 8,000 commits, each editing a node of its own, on a
  memory graph (as `bench-commit-writers`, `tests/perf/benchmarks.lisp`);
  after this unit, once for each level. `bench-memory-journal-open`:
  the open of a memory graph with an image of 20,000 nodes and 8,000
  commits after it, and the same after a checkpoint; for a plain graph
  and for a device. `bench-memory-open` has the checkpoint's own time.
- [x] **Step 4: The before**, three rounds, at this branch's base, on
  the development machine. The production host is on Kevin's word.
  The table goes on #10079.
- [x] **Step 5: Commit.**

### Task 2: A log that begins a segment and retires on request

**Files:**
- Modify: `commit-log.lisp`
- Test: `tests/commit-log-tests.lisp`

**Interfaces:**
- Produces: `(commit-log-begin-segment log)`: flush LOG, go on in a
  new segment, cut the old one's room; the caller keeps appends out;
  a log whose last segment holds no record is left as it is; signals
  `commit-not-durable` when the flush fails and `log-append-error`
  when the segment cannot be made (LOG is then as it was).
  `(commit-log-retire log mark)`: delete LOG's segments that hold
  nothing above the id MARK, but the last, the oldest first; => how
  many went. `(delete-commit-log-segments directory)`: delete every
  segment of a log that is not open, the oldest first.

- [x] **Step 1: Tests**, failing: after three records,
  `commit-log-begin-segment` then `(commit-log-retire log 3)` leave one
  segment with no record, and a close and an open read a log with
  `commit-log-highest-id` 0 that takes id 4; a retire with mark 2
  leaves both segments; `commit-log-begin-segment` twice in a row makes
  one segment; a copy of the directory taken between the two calls
  opens with the three records; a segment that cannot be deleted
  (`%delete-file` swapped to fail on the second of three) leaves the
  last two, and the log opens; `delete-commit-log-segments` with the
  same swap leaves a log that opens.
- [x] **Step 2: Run** `tests/run-suite.sh commit-log-suite`: they fail
  on the undefined functions.
- [x] **Step 3: Write the three**, on `%roll-segment` and
  `%retire-segments`, which the open and the close go on using.
- [x] **Step 4: Run** the suite: green. **Mutation:** with the flush
  taken out of `commit-log-begin-segment` its copy test fails.
- [x] **Step 5: Commit.**

### Task 3: A memory graph commits to the log and opens from it

**Files:**
- Modify: `memory-graph.lisp`, `transactions.lisp`, `graph-class.lisp`
- Create: `tests/memory-log-tests.lisp` (suite `memory-log-suite`, in
  `graph-db.asd` and `tests/windows-suites.txt`)
- Modify: the tests of the Files table's third row

**Interfaces:**
- Consumes: task 2's functions are not used yet.
- Produces: `(image-position graph)`, a slot of `memory-graph-mixin`,
  0 without an image: the position of the image on the disk.
  `(replay-floor graph)`, generic: the id above which an open applies
  the log's records; the mark, and for a memory graph its
  `image-position`. `(log-retire-mark graph)`, generic: the id at or
  below which segments may go; 0 for a feed, the applied id for a
  store on disk, `image-position` for a memory graph.
  `make-memory-graph` and `open-memory-graph` take `:durability`.

- [x] **Step 1: Tests**, failing, in `tests/memory-log-tests.lisp`.
  A crash is a copy of the open store's directory
  (`%copy-directory-tree`), opened under another name.
  - `a-memory-graph-commits-to-its-log`: after one commit `tx/` holds
    a `log-*.vgl` with one record and no `.txn` file.
  - `a-killed-memory-graph-opens-from-its-image-and-log`: three
    commits, a checkpoint, three more, the crash: all six are read,
    by lookup, by a view and by a unique index. The same lazy; with
    no image; for a hub and for a device, where the stamps and
    `op-applied-p` are checked too, and `map-peer-ops` gives the six
    ops.
  - `the-open-goes-by-the-image`: the same crash, and the mark's file
    names the sixth commit: the last three are applied all the same.
  - `an-open-raises-the-mark`: a checkpoint, a close, then the mark's
    file is written back to 0 and the segments deleted: the next
    commit's id is above the image's position, with a system clock
    and with `:system-clock nil`.
  - `a-close-without-its-checkpoint-keeps-the-log`: commits over three
    segments (`*log-segment-size*` bound small), ten rounds of
    `close-graph :snapshot-p nil` and an open: all are read, and `tx/`
    holds no segment without a record but the last (review focus 5).
  - `an-older-store-opens`: a store made under `*commits-to-files-p*`
    with commits, an image, more commits, and its crash; opened
    without the switch, it reads them all, goes on in a log, and after
    a commit and a second crash reads that too. Then review focus 1:
    a node edited in a file below the image and again in a record
    above it reads as the record left it.
  - `a-pull-stays-pending-after-a-crash` (review focus 2).
  - `a-memory-graph-takes-a-level`: `:relaxed` returns without a call
    of `commit-log-await`, `:strict` flushes before the apply, an
    unknown level signals; for make and for open.
- [x] **Step 2: Run** `tests/run-suite.sh memory-log-suite`: red.
- [x] **Step 3: The engine.** Take `uses-commit-log-p` off
  `memory-graph-mixin`. `open-store-log` becomes generic: a memory
  graph's has no heap to stamp, notes a feed as a store on disk does,
  and opens with `log-retire-mark`. `replay-commit-log` and
  `commit-log-replay-due-p` go by `replay-floor`; `close-store-log` by
  `log-retire-mark`. The two image readers set `image-position` from
  `highest-tx-id`. `%open-memory-graph-1`, after the image: raise the
  mark to `image-position` (`persist-highest-transaction-id`), open
  the log, replay the `.txn` files above the position
  (`recovery-transaction-files`, a method that leaves out the ids at
  or below it), then the log. `make-memory-graph` opens a log.
  `%abort-memory-graph-open` closes one.
- [x] **Step 4: Run** the suite: green but for what step 5 moves.
- [x] **Step 5: The tests that went by the files.** List them first
  (`grep -n 'transaction-files\|\.txn\|clear-memory-journal'` over the
  tests that make a memory graph: about 100 lines in 15 files), and
  sort each by the rule of the Global Constraints. The list, with the
  side each fell on, goes in the commit message.
- [x] **Step 6: Run** `tests/run-suite.sh` on `memory-log-suite`,
  `memory-graph-suite`, the peer suites and `acid-durability-suite`:
  green. Time each against the base: a commit now waits for a flush.
  A fixture whose suite takes half as long again, and that tests
  nothing of durability, opens its store `:relaxed`; the commit
  message lists those.
  **Mutations:** `replay-floor`'s memory method answering the mark
  fails `the-open-goes-by-the-image`; without the raise of the mark
  `an-open-raises-the-mark` fails; `log-retire-mark` answering the
  applied id fails `a-close-without-its-checkpoint-keeps-the-log`;
  without the method on `recovery-transaction-files` review focus 1's
  check fails.
- [x] **Step 7: Commit.**

### Task 4: The checkpoint

**Files:**
- Modify: `memory-graph.lisp`, `peer-streaming.lisp`
- Test: `tests/memory-log-tests.lisp`, `tests/peer-compact-tests.lisp`

**Interfaces:**
- Consumes: task 2's three functions; task 3's `image-position` and
  `log-retire-mark`.
- Produces: `%write-memory-checkpoint`'s order, under the manager
  lock: refuse a stopped store; flush the log; write the image; set
  `image-position` to the id the image was given; a device's
  pull-pending marker; the leftover `.txn` files; then, unless the
  log feeds, a new segment and the retiring.

- [x] **Step 1: Tests**, failing.
  - `a-checkpoint-flushes-first`: on a `:relaxed` store,
    `write-memory-image` swapped for one that compares the log's
    flushed position with its appended one: equal.
  - `an-image-holds-nothing-the-log-lacks` (the spec's test 3): a
    `:relaxed` device, 200 commits by four threads and a thread that
    checkpoints; at each image, a copy of the store with its log cut
    at the flushed position of that moment gives, by `map-peer-ops`,
    every op at or below the image's position.
  - `a-checkpoint-leaves-one-segment`, and `a-peer-keeps-its-segments`.
  - `a-crash-at-each-step-of-a-checkpoint`: the store copied before
    each step of the order above, and between two segments' deletion,
    opens with every commit; with an older store's `.txn` files, the
    copy between the image and their deletion too.
  - `a-stopped-store-writes-no-image`: an apply that fails after its
    first write stops the store; its close leaves `graph.img` octet
    for octet, the open has the commit whole, and
    `checkpoint-memory-graph` on the stopped store signals
    `store-not-accepting-error`.
  - `a-flush-that-fails-writes-no-image`.
  - `an-image-that-cannot-be-written` (review focus 4).
  - `a-checkpoint-beside-waiting-commits` (review focus 3).
  - In `tests/peer-compact-tests.lisp`: a compacted memory device has
    no segment and no replication log, opens, and pushes an op made
    after it.
- [x] **Step 2: Run** the two suites: red.
- [x] **Step 3: Write it**, and the check in the close's `:before`
  method; `%compact-memory-device` calls
  `delete-commit-log-segments` after its close.
- [x] **Step 4: Run**: green. **Mutations:** without the flush,
  `a-checkpoint-flushes-first` and `an-image-holds-nothing-the-log-lacks`
  fail; with the retiring before the image, the crash test fails;
  without the stop's check, `a-stopped-store-writes-no-image` fails.
- [x] **Step 5: Commit.**

### Task 5: A kill at every step, and the faults, for the memory roles

**Files:**
- Modify: `tests/commit-kill.lisp`, `tests/commit-kill.sh`,
  `tests/commit-steps-tests.lisp`

- [x] **Step 1: `CK_ROLE`** gains `memory`, `memory-hub` and
  `memory-device`: a plain store's rounds, the peer's step for the last
  two. The check opens the store, which is an image and a log, and
  reads the log as for a store on disk.
- [x] **Step 2: `CK_CHECKPOINT=1`**: the rounds are the steps of task
  4's order instead of a commit's; the store has commits before and
  after its last image; every round reads them all.
- [x] **Step 3: Run** `CK_ROLE=$r CK_LEVEL=$l tests/commit-kill.sh` for
  the three roles and the three levels, and with `CK_CHECKPOINT=1` for
  the three roles: every round's state is the one wanted, `log=ok`.
- [x] **Step 4: The faults** in `tests/commit-steps-tests.lisp`: the
  `:memory` fixture has a log now, so its steps are the log's; a
  `:memory-peer` role beside it. A fault, a time limit and the end of
  the thread before each step leave the store as
  `docs/commit-steps.md` says for a store on disk, and the store stops
  where one on disk does.
- [x] **Step 5: Commit.**

### Task 6: Docs, coverage, the after, Windows

**Files:** the documents of the Files table

- [x] **Step 1: `docs/commit-steps.md`**: the table of the files'
  steps is an older engine's, and a memory graph has the log's;
  the checkpoint's order, and what a kill at each step leaves.
  `docs/memory-graph-design.md`, section 7: the journal is the log.
  `memory-graph.lisp`'s head comment and the one above "Durability":
  two lines each and a pointer.
- [x] **Step 2: `docs/architecture.md`**, with the `diagrams` skill:
  the files of `tx/` for a memory graph; the commit path.
- [x] **Step 3: The manual** (`docs/vivace-graph-v3-doc.org`): the
  memory graph's durability, the levels' table, `:durability` on its
  two functions. `tests/README.md`; CLAUDE.md's lines on the `.txn`
  tricks and on `tx/`; `CHANGELOG.md`, with what changes for a caller:
  a commit waits for a flush, and `tx/` holds segments.
- [x] **Step 4: Coverage.** `tests/coverage.sh`, then
  `tests/coverage-report.py changed DIR experiment`: each line it lists
  gets a test or a reason in the handoff. The ways in, each with its
  test named there: a plain memory graph, a hub and a device; eager
  and lazy; both image formats and no image; made, opened clean,
  opened after a kill, opened from an older engine's files; the three
  levels; the close with and without its checkpoint;
  `checkpoint-memory-graph`; `compact-device`.
- [x] **Step 5: The after**: task 1's benches by turns with the base,
  three rounds, the three levels; `docs/perf-baselines.md` and #10079.
  And cl-llm's `tests-vivace` against this branch (a private ASDF
  registry), timed against the base: if they are slower by more than
  a tenth, an issue there for `:durability :relaxed`.
- [x] **Step 6: Windows.** `tests/windows.sh` on a Windows machine for
  `memory-log-suite`, `memory-graph-suite`, `commit-log-suite` and the
  peer suites: an image is renamed over one, and segments are deleted,
  beside open descriptors. Without a machine at hand the handoff says
  so, and the push waits for it.
- [x] **Step 7: Issues.** #10079: the handoff, `Ready for review:`.
  #10080: the files' path and its tests that can go; a memory peer's
  log is read through at each open, with task 1's numbers; the stamp
  for a memory graph's image (choice 6). #10046: an image says when a
  view was set aside.
- [x] **Step 8: Commit.**
