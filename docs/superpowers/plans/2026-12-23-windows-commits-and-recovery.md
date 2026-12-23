# Commits and recovery on Windows: implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** approved by Kevin and carried out on 2026-12-23 and 24, and merged
into `windows-port`; the boxes below were not ticked one by one. What was
decided on the way is listed on #10008.

**Goal:** On Windows a commit survives a killed process, a held file or a
low disk does not turn into lost or resurrected data, and the acid suite
and both kill scripts pass (#10008; phase 1, unit 4).

**Architecture:** Deletes of a store's files go through one function,
`%delete-file`, which on Windows waits for a program that holds the file.
A commit writes into its log file that it has been applied, through the
handle it still has open, and recovery passes over such a file. So a log
file that cannot go stops nothing, and goes later by itself.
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
- **An older log file that is replayed undoes a newer commit,** and no
  file has to be held for it: thread A has applied its commit and not yet
  deleted its file, thread B commits to the same node and deletes its own,
  and the process dies. The next open brings A's value back (#10027).
- **Replaying what was already applied is not clean either.** 300 files
  replayed twice gave back the right nodes and indexes, and 34 "already
  freed" errors from the reaper.
- **A flag in the log file ends both.** Tried in a prototype: B's value
  stays, 300 files that could not go were passed over, no reaper error. It
  costs 0.03 ms a commit.
- **A memory graph's checkpoint** that leaves the first of its files and
  deletes the second loses the second's commit. Leaving both does not.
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
  - a commit writes one byte more, into its log file, and recovery passes
    over a file that has it (Task 2);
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
- Task 2 and Task 4 are one commit each that applies to `experiment` by
  itself, since their bugs (#10027, #10021) are not Windows' own.

"Linux check: SUITES" means what it does in the first plan
(`2026-12-23-windows-first-store.md`, "The Linux check").

## Review focus

1. **A log file held for days in a store that is never closed.** Commits,
   reads and closes go on; no commit waits; the file goes at the first
   commit after it is let go. Task 2.
2. **A refused commit whose file cannot be removed.** It does not come to
   life at the next open. Task 2.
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
| `transactions.lisp` | the applied flag, the disk-room check, its deletes |
| `system-clock.lisp` | the mend after the read |
| `graph.lisp` | `close-graph :around`, `.dirty`, its deletes |
| `memory-graph.lisp`, `segment.lisp`, `peer-streaming.lisp`, `store-migration.lisp`, `transaction-streaming.lisp`, `unique-constraint.lisp` | their deletes and renames |
| `conditions.lisp`, `globals.lisp`, `package.lisp` | conditions, the limit, exports |
| `tests/applied-flag-tests.lisp` | new: Task 2's suite |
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
- Produces: `(%delete-file path &key (wait t))`, PATH a pathname or a
  namestring, `notinline`. Signals when it cannot, a missing file
  included. On POSIX it calls `cl:delete-file`; on Windows
  `%posix-unlink`, which tries again for a second unless WAIT is NIL.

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
    s through `%w32-hold`; `(%delete-file file :wait nil)` signals at once;
    `(%delete-file file)` returns, and the file is gone.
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

### Task 2: A log file that says it was applied (#10027)

**Files:**
- Modify: `transactions.lisp` (`%commit`, `finalize-tx-persistence`,
  `withdraw-transaction-file`, `mark-as-committed`, `cleanup-transaction`,
  `recovery-transaction-files`, `%recover-transaction-file`,
  `transaction-manager`), `transaction-streaming.lisp` (the slave's
  apply), `memory-graph.lisp` (`clear-memory-journal`), `graph.lisp`
  (`close-graph`), `graph-db.asd`
- Create: `tests/applied-flag-tests.lisp` (`applied-flag-suite`, in
  `graph-db-suite`)

**Interfaces:**
- Consumes: `%delete-file`.
- Produces:
  - `+tx-header-flags-offset+`, 8: the header's flags byte, unused until
    now, 0 in every file there is. `+tx-applied+`, 1.
  - `(%flag-transaction-file fd)`: writes `+tx-applied+` there.
  - `(transaction-file-flagged-p file)`.
  - `left-files`, a slot of the transaction manager: flagged files whose
    delete failed, oldest first, under a lock of its own.
  - `(delete-left-files tm &key wait)`: deletes from the oldest on, and
    stops at the first that stays. Never signals.

What each does with it:

| Where | What happens |
|---|---|
| A commit | flags its file under the manager lock, after the apply, through the handle it has open; then deletes it with `:wait nil`, or renames it to `.committed` where `*delete-committed-transaction-files*` is NIL. If that fails it logs a warning, adds the file to `left-files`, and has succeeded |
| The next commit | `delete-left-files` first |
| A close | `delete-left-files` with `:wait t`; what stays, stays flagged |
| A refused commit | flags its file, then deletes it |
| Recovery | deletes flagged files if it can and never replays one. For the rest: opens the file for writing before the replay, flags it after, deletes it |
| A slave's apply | as recovery does |
| A memory graph's commit | not flagged: its journal is its data |
| A memory graph's checkpoint | deletes its journal from the oldest on and stops at the first that stays; the next checkpoint goes on |

So no commit waits for a held file, no store stops, and nobody has to do
anything. What a stuck file costs is its own size on the disk.

If the flag cannot be written the disk itself is failing. The commit logs
an error that names the file, and deletes it as ever.

- [ ] **Step 1: Write the failing tests.** `with-kept-files (() &body)`
  swaps `%delete-file` for one that signals for a `.txn` file and goes to
  the real one for the rest. Each test closes, reopens and reads back.
  - `a-newer-commit-outlives-an-older-ones-file`: thread A commits
    `"one"` and stops in its delete; the main thread commits `"two"`; A's
    file stays, as after a kill. After a reopen, `"two"`.
  - `a-stuck-log-file-stops-nothing`: inside `with-kept-files`, 20 commits
    return, `with-transaction`, `with-read-snapshot` and `map-vertices`
    work, and `tx/` holds 20 files. After the first commit outside it,
    `tx/` is empty. The same with `*delete-committed-transaction-files*`
    NIL and the rename failing.
  - `stuck-files-are-never-replayed`: 100 random creates, updates and
    deletes over 20 unique keys, all kept; closed, reopened still kept,
    then reopened free. The nodes, the unique index and the ordered index
    are as before the close each time, the reaper logs no error, and
    `tx/` ends empty.
  - `a-refused-commit-stays-refused`: a master whose log append fails (as
    `%rl-fail-at` makes it) with the file kept. The commit signals, and
    after a reopen the node is absent.
  - `a-replayed-file-that-stays-is-not-replayed-again`: a `.txn` left by
    `%rl-commit-uncleaned`; the open runs kept; then `"two"`; after
    another reopen, `"two"`.
  - `a-slave-goes-on-past-a-stuck-file`: two transactions received with
    files kept; both are applied, and a reopen has the second.
  - `a-memory-checkpoint-leaves-no-gap`: `"one"`, `"two"`, a checkpoint in
    which only the first file stays: both are there after it, and a reopen
    reads `"two"`. The next checkpoint leaves none.
  - `a-file-without-the-flag-is-replayed`: flags byte 0, as every file
    before this has; the replay runs as today.
  - `w32-a-held-log-file-costs-no-wait`: a real holder (`%w32-hold`); 20
    commits take under a second in all.
- [ ] **Step 2: Run** `tests/run-suite.sh applied-flag-suite`. Expected:
  FAIL. The first reads `"one"`; the second's first commit signals.
- [ ] **Step 3: Implement** as the table says.
- [ ] **Step 4: Run** the suite, `recovered-log-suite`,
  `peer-recovery-suite`, `memory-graph-suite`. Expected: PASS.
- [ ] **Step 5: Take each part away** and see its test fail: the flag in
  `%commit`, the flag of a refused commit, the stop at the first file that
  stays in a checkpoint. Put them back.
- [ ] **Step 6: Commit,** alone, and check that it applies to
  `origin/experiment` as Task 4's does. The header's comment in
  `transactions.lisp` says what the byte means now.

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
- Test: `tests/disk-room-tests.lisp` (new, `disk-room-suite`),
  `tests/win32-tests.lisp`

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
- [ ] **Step 2: Run** `disk-room-suite` and `w32-suite`. Expected: FAIL.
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
  the list, with `system-clock-suite`, `applied-flag-suite` and
  `disk-room-suite`.
- [ ] **Step 2: Linux check:** `applied-flag-suite`, `disk-room-suite`,
  `open-hygiene-suite`, `system-clock-suite`, `recovered-log-suite`,
  `peer-recovery-suite`, `peer-cut-pull-suite`, `memory-graph-suite`,
  `detach-suite`, `segment-suite`, `store-migration-suite`,
  `posix-suite`, `graph-db/acid-test`, `tests/check-build-warnings.sh`,
  and five rounds of each kill script.
- [ ] **Step 3: Coverage** of the changed lines on both systems
  (`tests/coverage.sh`, `tests/coverage-report.py changed`). Each line no
  test ran gets a test or a reason.
- [ ] **Step 4: Commits are no slower.** 1,000 single-node commits, three
  runs before and after, one after the other, on Windows and on Linux,
  where the flag is new too. Before, once, on Windows: 7.8 ms each.
  Expected: within a tenth on both; the flag alone is 0.03 ms on Windows
  and not measured on Linux. If Linux is slower than that, stop and ask.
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
