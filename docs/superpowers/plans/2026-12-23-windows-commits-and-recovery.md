# Commits and recovery on Windows: implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** for review.

**Goal:** On Windows a commit survives a killed process, a held file or a
low disk does not turn into lost or resurrected data, and the acid suite
and both kill scripts pass (#10008; phase 1, unit 4).

**Architecture:** Deletes of a store's files go through one function,
`%delete-file`, which on Windows waits for a program that holds the file.
A commit log file that still cannot go gets a marker that recovery obeys.
An `:around` method of `close-graph` owns the `.dirty` marker, so every
kind of graph and every way to a close is judged in one place. Windows
refuses a commit while the disk has little room, before anything is
written.

**Tech stack:** Common Lisp (SBCL 2.6.11), CFFI, FiveAM, Bash.

**Spec:** `docs/superpowers/specs/2026-12-23-windows-port-design.md`, 4.2,
4.3 and 5 unit 4. Its section 4.7 was added with this plan.

## What was measured first (Windows, 2026-12-23)

- **A real kill already recovers.** Four rounds of
  `count-journal-kill.sh` and four of `lhash-split-kill.sh`, in copies
  adapted to Git Bash, lost nothing. Two of the four stores had a log file
  to replay.
- **A commit whose log file is held signals an error although it is saved
  and visible.** A caller that tries again commits twice, and the file is
  replayed at the next open over whatever came later.
- **A `.dirty` that is held is reported as "already gone"** and the close
  as complete. The next open refuses the store.
- **A commit flushes no mapped file.** A close makes 19 flushes, 145 ms in
  all for a small store.
- **Flushing in pieces costs nothing:** 30,000 scattered pages take 9.7 to
  10.5 s whole, in 64 MB pieces or in 8 MB pieces.
- **The acid suite passes but for one check** (66 of 67). It expects
  Windows to hand out handle numbers as Linux does. No handle leaks: 182
  before and after 740 commits.
- **Asking for the disk's free space takes 0.03 ms;** a commit takes 7.8.
- From Microsoft's documentation, not measured: a mapped write to a hole
  on a full disk raises an error at the write. Task 8 measures it.

## Global constraints

- Lisp: spaces only, 80 columns at most, terse comments that point at the
  spec or an issue.
- Public repository: no host names, and no private project is named, in
  code, docs, commit messages or issues.
- `linear-hash.lisp` and `backup.lisp` do not change. `shadow-store.lisp`,
  `system-restore.lisp` and `txn-log.lisp` belong to unit 5.
- **What changes on Linux and macOS is only this:**
  - three renames use `rename(2)`, as the others do (Task 1; it also fixes
    #10014);
  - a log file that cannot be deleted gets a marker, and one that is gone
    already counts as deleted (Task 2);
  - the journal is mended after its stream is closed (Task 3);
  - `.dirty` goes after a peer's last files are written, not before, and a
    close that lost writes or left its marker signals (Task 4).

  `%delete-file` is `cl:delete-file` there, and the disk's room is not
  asked.
- An error names the file and the cause, and says what the caller has:
  committed or not, saved or not.
- A test that swaps a function in does it with `unwind-protect`, and the
  function is declaimed `notinline`.
- No test is changed to pass. The one exception is named in Task 7 with
  its reason.
- FiveAM names share one package: grep `tests/` before naming a test.
- On Windows, one image that maps files at a time.
- One branch off `windows-port`: `windows-port-recovery`.
  `origin/experiment` is merged into `windows-port` first. Nothing is
  pushed.
- Every commit that changes source changes a doc: the CHANGELOG under
  "Unreleased", and `docs/windows.md` where it says otherwise today.
- Task 4 is one commit that applies to `experiment` by itself, since its
  bug (#10021) is not Windows' own.

"Linux check: SUITES" means what it does in the first plan
(`2026-12-23-windows-first-store.md`, "The Linux check").

## Review focus

1. **The log file is still held at the next open.** The store opens, the
   file is passed over again, and a later open deletes it. Task 2.
2. **A refused commit whose file cannot be removed.** It does not come to
   life at the next open, and its id is not given to another. Task 2.
3. **A graph closed twice after a close that lost writes.** The second
   close does nothing: `.dirty` stays. Task 4.
4. **Room comes back after a commit was refused for lack of it.** The same
   open graph commits again. Task 5.
5. **A bulk load, which writes no log files, on a low disk.** It is
   refused as a commit is. Task 5.

## Files

| File | What changes |
|---|---|
| `posix.lisp`, `win32.lisp` | `%delete-file`, `%disk-room`; the flush's retry codes |
| `win32-map.lisp` | flushing in pieces |
| `mmap.lisp` | `munmap-file` reports a failed flush |
| `transactions.lisp` | the marker, the disk-room check, its deletes |
| `system-clock.lisp` | the mend after the read |
| `graph.lisp` | `close-graph :around`, `.dirty`, its deletes |
| `memory-graph.lisp`, `segment.lisp`, `peer-streaming.lisp`, `store-migration.lisp`, `transaction-streaming.lisp`, `unique-constraint.lisp` | their deletes and renames |
| `conditions.lisp`, `globals.lisp`, `package.lisp` | conditions, the limit, exports |
| `tests/spent-transaction-tests.lisp` | new: Task 2's suite |
| `tests/env.sh`, both kill scripts | Git Bash; one saved image |

---

### Task 1: Deletes that wait

**Files:**
- Modify: `posix.lisp`, `win32.lisp`; the plain deletes and renames at
  `transactions.lisp:2690, 2851, 2886, 3733, 3735, 3861`,
  `graph.lisp:517, 731, 1684`, `memory-graph.lisp:253, 1067`,
  `mmap.lisp:237`, `segment.lisp:668, 741, 843`,
  `peer-streaming.lisp:1662, 1797, 1807, 2150`,
  `store-migration.lisp:135`, `transaction-streaming.lisp:381`,
  `unique-constraint.lisp:1137`
- Test: `tests/posix-tests.lisp`, `tests/win32-tests.lisp`

**Interfaces:**
- Produces: `(%delete-file path)`, PATH a pathname or a namestring,
  `notinline`. Signals when it cannot, a missing file included. On POSIX
  it calls `cl:delete-file`; on Windows `%posix-unlink`.

- [ ] **Step 1: Write the failing tests**
  - `store-deletes-go-through-one-function` (`posix-suite`): reads every
    `.lisp` file at the top of the tree but `posix`, `win32`,
    `linear-hash`, `vev-index`, `backup`, `shadow-store`,
    `system-restore`, `txn-log` and `test*`; skips comment lines; expects
    no `(delete-file`, `#'delete-file`, `(rename-file`,
    `uiop:delete-directory-tree` or `uiop:delete-file-if-exists`. A
    failure lists `file:line`.
  - `delete-file-says-when-there-is-none` (`posix-suite`): `signals error`
    for a name that does not exist; a file with a space in its name goes.
  - `w32-delete-file-waits-for-a-holder`: a thread holds the file for 0.3
    s through `%w32-hold`; `(%delete-file file)` returns, and the file is
    gone.
- [ ] **Step 2: Run them.** `tests/run-suite.sh posix-suite`, then
  `w32-suite`. Expected: FAIL, `%DELETE-FILE` undefined, and the first
  test lists 22 places.
- [ ] **Step 3: Add `%delete-file`** to both files, and call it at the
  places above. The three renames become `%posix-rename` with
  `uiop:native-namestring` of both names. Nothing may handle `file-error`
  from these any more (`graph.lisp:1685` is the only place, and Task 4
  replaces it; until then it handles `error`).
- [ ] **Step 4: Run** `posix-suite`, `w32-suite`,
  `store-migration-suite`, `segment-suite`, `unique-constraint-suite`,
  `memory-graph-suite`. Expected: PASS.
- [ ] **Step 5: Commit** with the CHANGELOG and `docs/windows.md`
  ("Most deletes do not wait yet" goes).

### Task 2: A log file that cannot be deleted

**Files:**
- Modify: `transactions.lisp` (`withdraw-transaction-file`,
  `mark-as-committed`, `cleanup-transaction`,
  `recovery-transaction-files`, `recover-transactions`),
  `memory-graph.lisp` (`clear-memory-journal`), `conditions.lisp`,
  `package.lisp`, `graph-db.asd`
- Create: `tests/spent-transaction-tests.lisp`
  (`spent-transaction-suite`, in `graph-db-suite`)

**Interfaces:**
- Consumes: `%delete-file`.
- Produces:
  - `(%spend-transaction-file file remove)`: calls the function REMOVE on
    FILE. Returns `:gone` when FILE is no longer there, whatever REMOVE
    signalled. Otherwise writes an empty file of the same name and type
    `txn-spent`, warns `transaction-file-left-warning` and returns
    `:marked`. When the marker cannot be written either, signals
    `transaction-file-left-error`.
  - Both conditions, exported, with the readers
    `transaction-file-left-file` and `transaction-file-left-cause`.
  - The `accepting-p` state `:log-file-left`.

Who calls it, and what a signal does there:

| Caller | On `transaction-file-left-error` |
|---|---|
| `cleanup-transaction` (a commit) | warns, sets `:log-file-left`; the commit succeeds |
| `withdraw-transaction-file` (a refused commit) | logs, sets `:log-file-left`; the commit's own error goes on |
| `%recover-transaction-file`, the slave's apply | goes to the caller: the open or the session ends |
| `clear-memory-journal` | goes to the caller: the checkpoint is written, the graph stays open |

In the state `:log-file-left` the store refuses new transactions
(`store-not-accepting-error`) until it is opened again. A log file left
with no marker is harmless only while nothing newer is committed.

- [ ] **Step 1: Write the failing tests.** `with-kept-files ((&rest
  types) &body)` swaps `%delete-file` and `%posix-rename` for ones that
  signal for a source of one of the TYPES, and goes to the real one for
  the rest. Each test closes, reopens and reads back.
  - `a-commit-whose-log-file-stays-succeeds`: with `"txn"` kept, a commit
    setting `label` to `"one"` returns and warns
    `transaction-file-left-warning`; `tx/` holds one `.txn` and one
    `.txn-spent`. Outside it a second commit sets `"two"`. After a reopen
    the label is `"two"` and `tx/` holds neither.
  - `a-kept-log-file-that-is-renamed`: the same with
    `*delete-committed-transaction-files*` NIL.
  - `a-spent-file-is-passed-over-again`: the reopen runs with `"txn"` kept
    too; it opens, `"two"`, both files still there; the open after that
    removes both.
  - `a-refused-commit-stays-refused`: a master whose log append fails
    (`%posix-pwrite-octets` signals on the log's descriptor, as
    `%rl-fail-at` does) with `"txn"` kept. The commit signals. After a
    reopen the node is absent, and the next commit's id is above the
    refused one's.
  - `no-marker-either-stops-the-store`: with `"txn"` kept and
    `%posix-open` signalling for `txn-spent`, the commit returns and
    warns, the value is visible, and the next `with-transaction` signals
    `store-not-accepting-error`. After a reopen both work.
  - `a-replayed-file-that-stays-is-not-replayed-again`: a `.txn` left by
    `%rl-commit-uncleaned`; the open runs with `"txn"` kept; then
    `"two"`; after another reopen, `"two"`.
  - `a-memory-graph-checkpoint-with-a-kept-file`: `"one"` committed,
    `"two"` committed, `checkpoint-memory-graph` with only the first
    `.txn` kept, close with `:snapshot-p nil`; after a reopen `"two"`.
  - `w32-a-commit-whose-log-file-is-held`: the first test with a real
    holder (`%w32-hold`) in place of the swap.
- [ ] **Step 2: Run** `tests/run-suite.sh spent-transaction-suite`.
  Expected: FAIL. The first test's commit signals; the memory test reads
  `"one"`.
- [ ] **Step 3: Implement.** `recovery-transaction-files` leaves out what
  has a marker, listing `*.txn-spent` once. `recover-transactions` first
  tries to delete each marked file, then its marker, in that order, and
  keeps both when the file stays. `withdraw-transaction-file` also calls
  `persist-highest-transaction-id` with the id when it returns `:marked`:
  a reopened store seeds its counter from that, and an id used again would
  put a live commit under an old marker.
- [ ] **Step 4: Run** the suite, `recovered-log-suite`,
  `peer-recovery-suite`, `memory-graph-suite`. Expected: PASS.
- [ ] **Step 5: Take the check away.** With the marker filter in
  `recovery-transaction-files` removed, the first test must read `"one"`.
  With the watermark line removed, `a-refused-commit-stays-refused` must
  fail on the id. Put both back.
- [ ] **Step 6: Commit.**

### Task 3: Mending the system journal

**Files:**
- Modify: `system-clock.lisp` (`journal-records`)
- Test: `tests/system-clock-tests.lisp` (existing),
  `tests/windows-suites.txt`

**Interfaces:** none new. `journal-records` returns, warns and signals as
its docstring says today, and still holds the clock's lock throughout.

- [ ] **Step 1: Run** `tests/run-suite.sh system-clock-suite` on Windows.
  Expected: FAIL, five tests, Windows error 32.
- [ ] **Step 2: Implement.** The read loop keeps the byte position of a
  torn record. After `with-open-file` has closed the stream,
  `%journal-truncate-to` runs if the clock holds its lock, and then the
  warning. Damage in the middle still signals from inside the loop,
  before anything is written.
- [ ] **Step 3: Run it again.** Expected: PASS. Add the suite to
  `tests/windows-suites.txt`.
- [ ] **Step 4: Commit.**

### Task 4: A close that says what it lost (#10021)

**Files:**
- Modify: `mmap.lisp` (`munmap-file`), `graph.lisp` (`close-graph`, its
  `:after` for a peer, a new `:around`), `conditions.lisp`, `package.lisp`
- Test: `tests/open-hygiene-tests.lisp`, `tests/peer-cut-pull-tests.lisp`

**Interfaces:**
- Produces, exported:
  - `flush-failed-warning` (`flush-failed-path`), from `munmap-file` with
    `:save-p t` when `sync-region` returns -1. It still unmaps and closes.
  - `close-lost-writes-error` (`close-lost-writes-location`,
    `close-lost-writes-files`): the close is complete, some of the store
    is not on disk, `.dirty` stays. Its report says that what was written
    since the last good close may be missing, and to restore from a backup
    if it matters.
  - `dirty-marker-left-error` (`dirty-marker-left-location`,
    `dirty-marker-left-cause`): the close is complete and everything is
    saved, but `.dirty` could not be removed; delete it by hand.
- Produces, internal: `*unflushed-files*`, bound by the `:around` method.

`close-graph :around ((graph graph))` does nothing more than the next
method when the graph is not open. Otherwise it collects each
`flush-failed-warning` into `*unflushed-files*` and muffles it, runs the
other methods, a memory graph's `:before` and a peer's `:after` among
them, and only then settles `.dirty`: kept, removed, "already gone" as
today, or left. It signals last, and returns the primary method's values.
A peer's `:after` keeps its pull-pending marker while
`*unflushed-files*` is not empty.

- [ ] **Step 1: Write the failing tests.** `%map-flush` is swapped for one
  that returns -1, for every file or for the ones named.
  - `a-close-that-lost-writes-says-so`: `close-lost-writes-error` naming
    `heap.dat`; `.dirty` is there; `graph-open-p` is NIL and
    `lookup-graph` finds nothing; `open-graph` signals
    `store-not-closed-cleanly-error`, and opens with
    `:if-not-closed :recover`.
  - `a-second-close-leaves-the-marker`: `close-graph` again returns, and
    `.dirty` is still there.
  - `a-peer-close-that-lost-its-op-ids`: only `applied-ops/` fails; the
    same error, `.dirty` there.
  - `a-device-close-that-lost-writes-keeps-its-pull-pending`
    (`peer-cut-pull-suite`).
  - `a-detach-that-lost-writes-returns-no-handle`: `detach-store` signals
    the same error.
  - `a-compaction-that-lost-writes-stops`: `compact-device` signals it and
    the store it was compacting is still where it was.
  - `a-marker-that-stays-is-not-already-gone`: `%delete-file` signals for
    `.dirty`; `dirty-marker-left-error`, no
    `dirty-marker-already-gone-warning`.
- [ ] **Step 2: Run** `open-hygiene-suite` and `peer-cut-pull-suite`.
  Expected: the seven FAIL; the existing "already gone" test passes.
- [ ] **Step 3: Implement** as above.
- [ ] **Step 4: Run** both suites, `mmap-paths-suite`, `reopen-suite`,
  `store-migration-suite`. Expected: PASS.
- [ ] **Step 5: Take each part away** (the collecting, the peer's
  condition) and see its test fail. Put it back.
- [ ] **Step 6: Commit,** alone, and check that it applies to
  `origin/experiment` with `git cherry-pick -n` in a throwaway worktree,
  apart from the `%delete-file` call. Note on #10021 which commit it is,
  and that a vector segment's close flushes nothing and so cannot say.

### Task 5: Not filling the disk

**Files:**
- Modify: `win32.lisp`, `posix.lisp`, `transactions.lisp` (`%commit`,
  `recover-transactions`), `globals.lisp`, `conditions.lisp`,
  `package.lisp`
- Test: `tests/spent-transaction-tests.lisp`, `tests/win32-tests.lisp`

**Interfaces:**
- Produces:
  - `(%disk-room path)`: octets this user may still write on the disk of
    the directory PATH (`GetDiskFreeSpaceExW`, the first figure). NIL on
    Linux and macOS, "not known here". `notinline`.
  - `*minimum-disk-room*`, exported, 256 MB; NIL turns the check off.
  - `(check-disk-room graph)`: signals `disk-room-low-error`
    (`disk-room-low-location`, `disk-room-low-room`), exported, for a
    graph with mapped files when `%disk-room` gives less. Does nothing for
    a memory graph, whose log write fails by itself.

`%commit` calls it before the log file is prepared, for a transaction with
writes, so nothing has to be undone. `recover-transactions` calls it when
there is something to replay. A slave's and a device's applies come with
phase 2 (#10011).

- [ ] **Step 1: Write the failing tests,** with `%disk-room` swapped for a
  number, so they run on every platform.
  - `a-commit-on-a-low-disk-is-refused`: `disk-room-low-error`; nothing in
    `tx/`; the node is not found; then with room again the same graph
    commits.
  - `a-bulk-load-on-a-low-disk-is-refused`: the same for a graph with
    `wal-suppressed-p` set.
  - `a-replay-on-a-low-disk-waits`: `open-graph` on a store with a `.txn`
    signals; the `.txn` is still there; with room the open replays it.
  - `reading-needs-no-room`: a `with-transaction` that only reads.
  - `w32-disk-room`: positive for the temporary folder; signals for a
    drive that does not exist.
- [ ] **Step 2: Run** `spent-transaction-suite` and `w32-suite`. Expected:
  FAIL.
- [ ] **Step 3: Implement.**
- [ ] **Step 4: Run them again.** Expected: PASS.
- [ ] **Step 5: File the Linux and macOS twin** as an issue: a full disk
  can stop a commit half applied there too, `statvfs` would answer
  `%disk-room`, and it is not measured. Search first.
- [ ] **Step 6: Commit.** `docs/windows.md`: "Do not let the disk fill"
  becomes what happens when it does.

### Task 6: Flushing in pieces

**Files:**
- Modify: `win32-map.lisp` (`%map-flush`), `win32.lisp`
  (`%call-retrying`)
- Test: `tests/win32-tests.lisp`

**Interfaces:**
- Produces: `+flush-piece+`, 64 MB; `(%flush-pieces low high)`, a list of
  `(start size)` in order, none longer than that;
  `+error-log-file-full+`, 1502; `%call-retrying`'s `:code` becomes
  `:codes`, a list, default `(32)`.

This is a guess at what keeps clear of the crash of 2026-12-23, when five
images flushed at once and NTFS reported its journal full (C0000188, which
a program sees as 1502). Nothing shows that it does. It costs nothing, and
an error 1502 is now waited out and not lost.

- [ ] **Step 1: Write the failing tests.**
  - `w32-flush-pieces-cover-the-range`: for 0, 1, 64 MB, 64 MB + 1 and 200
    MB from an address that is no multiple of 64 MB, the pieces join end
    to end, start at LOW, end at HIGH, and none is longer than 64 MB.
  - `w32-a-flush-of-many-pieces-reaches-the-file`: a 200 MB sparse file
    with one octet written at 0, 70 MB, 130 MB and its last octet;
    `%map-flush` returns 0 and the file, read by descriptor, has all four.
  - `w32-retrying-waits-for-the-code-it-is-given` gains 1502.
- [ ] **Step 2: Run** `w32-suite`. Expected: FAIL.
- [ ] **Step 3: Implement.** `FlushFileBuffers` stays one call, after all
  pieces.
- [ ] **Step 4: Run** `w32-suite`, `mmap-paths-suite`. Expected: PASS.
- [ ] **Step 5: Commit.**

### Task 7: Real kills, and the acid suite

**Files:**
- Modify: `tests/env.sh`, `tests/count-journal-kill.sh`,
  `tests/lhash-split-kill.sh`, `tests/run-suite-test.sh`,
  `tests/acid/durability-tests.lisp`, `tests/README.md`,
  `docs/windows.md`

**Interfaces:**
- Produces, in `tests/env.sh`: `program_of PID` prints the last part of
  the program's path (`ps -o comm=`, or `/proc/PID/exename` in Git Bash);
  `core_image TREE FILE` saves an SBCL image of TREE's `graph-db/core`.

- [ ] **Step 1: Run both scripts** on Windows as they are. Expected: FAIL,
  no writer starts.
- [ ] **Step 2: Implement.** Both use `env.sh` for the registry and
  `native_path` for `KJ_ROOT`, `LK_ROOT` and the file they load; check the
  writer with `program_of`; and start every image from one `core_image`,
  kept in their scratch folder, in place of loading the system each time.
  `KJ_TREE` and `LK_TREE` name the tree that image is made from. The heap
  stays 4096 and 2048 MB, but `TEST_HEAP` on Windows. `cp -a` in Git Bash
  keeps a store's holes (measured), so the copy of a killed store stays.
- [ ] **Step 3: `run-suite-test.sh` checks `program_of`** on a live SBCL
  and on a pid that is gone (prints nothing).
- [ ] **Step 4: The one test that changes.**
  `commits-leave-no-descriptor-open` asks for the lowest free descriptor,
  which Windows does not promise. `%lowest-free-descriptor` becomes
  `%open-descriptors`, and on Windows answers with
  `GetProcessHandleCount`; elsewhere it stays as it is. Check that it can
  still fail: with the `%posix-close` in `%commit` taken out it must fail
  on both systems.
- [ ] **Step 5: Run on Windows,** one after the other:
  `tests/count-journal-kill.sh 20`, the same with
  `KJ_BACKEND=bplus-tree`, `tests/lhash-split-kill.sh`, and
  `tests/run-system-tests.sh graph-db/acid-test`. Expected: exit 0 for
  each; "rounds settled by the journal" above 0 on the skip list.
- [ ] **Step 6: Commit.** `docs/windows.md` says how to run all three
  after a merge.

### Task 8: The whole of it

- [ ] **Step 1: On Windows** `tests/windows.sh`. Expected: every suite in
  the list, `system-clock-suite` and `spent-transaction-suite` with them.
- [ ] **Step 2: Linux check:** `spent-transaction-suite`,
  `open-hygiene-suite`, `system-clock-suite`, `recovered-log-suite`,
  `peer-recovery-suite`, `peer-cut-pull-suite`, `memory-graph-suite`,
  `detach-suite`, `segment-suite`, `store-migration-suite`,
  `posix-suite`, `graph-db/acid-test`, `tests/check-build-warnings.sh`,
  and five rounds of each kill script.
- [ ] **Step 3: Coverage** of the changed lines on both systems
  (`tests/coverage.sh`, `tests/coverage-report.py changed`). Each line no
  test ran gets a test or a reason.
- [ ] **Step 4: Commits are no slower.** 1,000 single-node commits, three
  runs before and after, one after the other. Before, once: 7.8 ms each.
  Expected: within a tenth.
- [ ] **Step 5: A disk that is really full.** Needs an administrator, so
  the user attaches a 3 GB NTFS virtual disk with one command. On it: fill
  the disk to 300 MB, commit until it is refused; then with
  `*minimum-disk-room*` NIL commit until something breaks, close, reopen.
  Write down where the failure shows (the write, the flush or neither),
  what the close says and what the reopened store holds.
  `docs/windows.md` gets the answer. If a failure shows nowhere, stop and
  ask: the check is then the only protection, and 256 MB may be too
  little.
- [ ] **Step 6: One fresh reviewer** of the whole branch, with this plan,
  the spec and the review focus. One pass of fixes, each with a test that
  failed first.
- [ ] **Step 7: Merge into `windows-port`,** close #10008, update #10003,
  #10021 and `docs/windows.md`: what is safe to keep in a store on
  Windows, and what still is not (copies, restore, backup).
