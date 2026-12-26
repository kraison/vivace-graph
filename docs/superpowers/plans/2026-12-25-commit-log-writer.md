# The Commit Log's Writer and Reader: Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** approved by Kevin on 2026-12-25 with choice 1 (the stamp
with this unit), and built the same day on `commit-log-10077`. How it
came out differs in places; `docs/commit-steps.md` describes the code,
and the handoff on #10077 lists each decision taken on the way. The
largest: a store also stops when a commit's apply fails after its
append (found by the review; spec, section 14, point 10); old versions
are still removed inside `apply-transaction`, after the mark; a
segment's number only orders the segments; and the numbers of task 8
were not taken on the development machine, whose disk's flush time
moved between 1 ms and seconds that day (#10090).

**Goal:** A plain store on disk records each commit in one append-only
log, flushed before the commit returns, and an open replays the records
above the applied-through mark and nothing else (GH #10077, unit 2 of
#10085).

**Architecture:** A new file, `commit-log.lisp`, owns the log's files:
segments, records, the append, the shared flush, the reader, and what
happens when one of them fails. `%commit` calls it in place of the
`.txn` file's steps; the open calls it in place of `recover-transactions`.
A master, a slave, a peer and a memory graph keep their files until
units 3 and 4, so both paths live side by side behind
`uses-commit-log-p`.

**Tech Stack:** Common Lisp (SBCL; CCL and ECL arms kept), CFFI
(`fdatasync`, `fcntl`, `pread`), bordeaux-threads, FiveAM, Bash, TLA+.

**Spec:** `docs/superpowers/specs/2026-12-24-durable-commit-log-design.md`,
sections 2, 4, 5, 6 and 11 (1 to 4, and 8). The model is
`docs/tla/Commit.tla`; `docs/tla/README.md` has its cases. The steps as
they are today: `docs/commit-steps.md`.

**The order with #10044, #10045 and #10046** was agreed with the Windows
port's session on 2026-12-25 (#10077): this unit first; then #10045 and
#10044 on the log; unit 3, then #10046.

## Choices to check

Mine, for Kevin to confirm or change. The six changes the model made to
the spec are in its section 14, point 9, and are not repeated here.

1. **The store's stamp comes with this unit, for a plain store** (the
   spec has it in unit 5). After a kill, an older engine would open a
   store whose last commit is only in the new log, and apply part of it.
   So a plain store gets storage version 4 at its first open by this
   code, and this code opens 3 and 4. A master, a slave and a peer are
   stamped when unit 3 moves them. Experiment's next release is then a
   major one from this unit on.
2. **Leftover `.txn` files are settled at that first open** (also from
   unit 5), as the old open does, once.
3. **A plain store's old segments go at an open and at a close**: those
   wholly at or below the mark, but the last. Without this the log
   grows until unit 5.
4. **The CRC is computed over the body first, then the kind and the
   id**, and the body's own header keeps id 0 in the log. All but nine
   octets are then summed before the lock; the feed (unit 3) writes the
   id into the header as it sends.
5. **A transaction with no writes gets no record and waits for no
   flush.** Today it gets a file. Its id and its hooks stay.
6. **The stop of this unit:** the store takes no new transaction
   (`store-not-accepting-error`, reason `:stopped`) until it is closed
   and opened. Reads go on. #10045 builds the rest on that.
7. **The level is an option of the open**, `:durability`; it is not
   stored in the store.
8. **`commit-not-durable` is an error**, signalled from
   `with-transaction` in place of its value. The after-commit hooks are
   not called, and the log says so, as for a late time limit.

## Global Constraints

- Branch `commit-log-10077`, in `.worktrees/commit-log-10077`; one
  commit a task; no push. An image started there registers the worktree
  first (CLAUDE.md, "A worktree loads the main checkout's code").
- Levels: `:strict`, `:flushed` (the default), `:relaxed`.
  `*log-flush-interval*` is 0.005 s. A segment is 64 MiB
  (`*log-segment-size*`).
- A record: 8 octets length of what follows, 4 CRC-32C, 1 kind (1: a
  transaction), 8 transaction id, then the body. Integers as
  `serialize-uint64` writes them.
- The body is `(bytes tx)` as `assemble-tx-bytes` makes it: the peer
  wire's octets do not change, nor does `*peer-protocol-version*`.
- The flush: `fdatasync` on Linux, `fcntl` `F_FULLFSYNC` (51) on macOS.
- From the Windows port (#10077): the flush has a descriptor of its
  own, open for writing; the reader has one too; an append goes to a
  known offset under the manager lock, never to "the end"; the log is
  never mapped; an old segment is deleted with `%delete-file :wait nil`
  and tried again later. Keep one place before the append where the
  record's size is known, and one before the replay where the sum of
  the octets above the mark is: `check-disk-room` goes there at the
  port's merge.
- `left-files`, `unmarked-files`, `apply-transaction-file`,
  `with-pull-lock` and the files' part of the open and the close stay,
  for the roles that keep their files.
- A special variable is `defvar`ed in `globals.lisp`. A function a test
  swaps is declaimed `notinline`. A reader conditional that wraps a
  value or a body has an `#+ecl` arm.
- Lisp: spaces only, 80 columns, terse comments that point at
  GH #10077. No host name in any file or commit message.
- Grep `tests/` before naming a test or a helper. Run one suite with
  `tests/run-suite.sh SUITE`; never `fiveam:run!`.
- Watch each test fail without its code. Before the handoff:
  `tests/coverage.sh`, then `tests/coverage-report.py changed DIR BASE`,
  and `tests/check-build-warnings.sh`.
- No thread of a test or of a closed store is left running.
- ECL and CCL are not run; the handoff says so.

## Review Focus

1. **A transaction with no writes**, which callers use to read: no
   record, no flush, no wait. Test in task 5.
2. **A full disk at the append**: the commit is refused, the log is as
   before it, and the next commit goes through once there is room.
   Test in task 4.
3. **A time limit that ends a caller while it waits for the flush**: it
   leaves, its commit stands, and the next commit's flush is not held
   up by it. Test in task 4.
4. **A record larger than a segment**: it is one record in one segment,
   which is then longer than 64 MiB. Test in task 3.
5. **A `:relaxed` store closed right after a commit**, and a second
   store in the process when one stops: the close flushes; the other
   store goes on. Tests in tasks 6 and 4.

## Files

| File | For |
|---|---|
| `crc32c.lisp` (new) | CRC-32C |
| `posix.lisp` | `%posix-fdatasync`, `%posix-pread-octets` |
| `commit-log.lisp` (new) | segments, records, append, flush, reader, the stop's note and new segment |
| `conditions.lisp`, `globals.lisp`, `package.lisp` | the conditions, the variables, the exports |
| `graph-class.lisp`, `graph.lisp` | the log and the level of a store; the open, the close, the stamp |
| `transactions.lisp` | `%commit`, `call-with-transaction`, `with-transaction`, the replay |
| `tests/crc32c-tests.lisp`, `tests/commit-log-tests.lisp`, `tests/commit-durability-tests.lisp` (new) | |
| `tests/commit-steps-tests.lisp`, `tests/commit-kill.lisp`, `tests/commit-kill.sh`, `tests/applied-flag-tests.lisp` | the steps and the kills, by role |
| `tests/perf/lock-waits.lisp` | `DURABILITY` |
| `docs/commit-steps.md`, `docs/tla/README.md`, `docs/architecture.md`, `docs/vivace-graph-v3-doc.org`, `docs/perf-baselines.md`, `CHANGELOG.md` | |

---

### Task 1: CRC-32C and the two calls

Well specified and checkable: a local-agent worker's.

**Files:** create `crc32c.lisp` (core chain, after `"utilities"`) and
`tests/crc32c-tests.lisp` (in `graph-db/test`, after
`"tried-lock-tests"`); modify `posix.lisp`, `tests/posix-tests.lisp` if
there is one, else the new test file.

**Interfaces, produces:**
- `(crc32c octets &key (start 0) end (crc 0))` => `(unsigned-byte 32)`.
  `(crc32c b :crc (crc32c a))` is the sum of A followed by B. The
  Castagnoli polynomial, reflected (#x82F63B78), table-driven, no
  consing after load.
- `(%posix-fdatasync fd)`: signals on failure with the errno, as
  `%posix-ftruncate` does. Linux `fdatasync`; elsewhere `fcntl(fd, 51)`.
- `(%posix-pread-octets fd octets offset &optional (count (length octets)))`
  => the octets read, fewer than COUNT only at the end of the file.
- All three `notinline`.

- [ ] **Step 1: Tests.** `crc32c-suite`:
  `(is (= #xE3069283 (crc32c (ascii "123456789"))))`;
  32 octets of 0 => `#x8A9136AA`; 32 of #xFF => `#x62A8AB43`; the
  octets 0 to 31 => `#x46DD794E` (RFC 3720, B.4); every split of a
  1,000-octet random vector in two gives the whole's sum through
  `:crc`; `:start` and `:end`. `%posix-pread-octets` reads what
  `%posix-pwrite-octets` wrote at an offset, and 3 of 8 asked at the
  end; `%posix-fdatasync` returns on a file and signals on a closed
  descriptor.
- [ ] **Step 2:** `tests/run-suite.sh crc32c-suite`: the build fails.
- [ ] **Step 3:** Implement. Time 1 MiB: say the MiB a second in the
  commit message.
- [ ] **Step 4:** The suite passes; `tests/check-build-warnings.sh`.
- [ ] **Step 5:** Commit: `crc32c, fdatasync and a positioned read (GH #10077)`.
  Say on #10077 that `%posix-pread-octets` and `%posix-fdatasync` exist,
  for the Windows side.

### Task 2: The before

**Files:** `tests/perf/lock-waits.lisp`, `docs/perf-baselines.md`.

The lock's tables at 36b18b1 in `docs/perf-baselines.md` are the
before on three machines. This task makes the same bench able to say
the level, and takes today's numbers on the development machine once
more, since after and before are run by turns in task 8.

- [ ] **Step 1:** `lock-waits.lisp` reads `DURABILITY` (`strict`,
  `flushed`, `relaxed`; unset: the store's default) and passes it to
  `make-graph` when the engine knows `:durability`; its line names it.
- [ ] **Step 2:** `WRITERS=1`, `4`, `16`, three rounds each, at this
  branch's base. Keep the lines for task 8.
- [ ] **Step 3:** Commit: `perf: the writers' bench names its level (GH #10077)`.

### Task 3: The log's files: segments, records, the reader

**Files:** create `commit-log.lisp` (core chain, after `"serialize"`
and `"crc32c"`, before `"transactions"`), `tests/commit-log-tests.lisp`;
modify `conditions.lisp`, `globals.lisp`.

**Interfaces, produces:**
- `(defvar *log-segment-size* (* 64 1024 1024))`.
- Conditions: `commit-log-damaged-error` (file, offset),
  `log-behind-data-error` (location), both errors.
- A segment: `tx/log-<16 hex digits>.vgl`, the digits one above the
  highest id the log held when it was made. Its header, 40 octets: the
  8 octets `VGLOG001`; that id; the name's id of the segment before it,
  or 0; where that segment ends, in octets; a CRC-32C of the 32.
- `(open-commit-log directory &key (mark 0) (with-lock #'funcall) on-stop)`
  => a `commit-log`. WITH-LOCK is called with a function to run while
  nobody appends; ON-STOP once, with the cause, when the log stops
  (task 4). In order: signal `log-behind-data-error` if `log-in-doubt` is there;
  read every segment up to the end its successor names, a record not
  whole before that being `commit-log-damaged-error`; cut the last at
  its first record that is not whole; flush it; delete the segments
  wholly at or below MARK, but the last; begin a segment, flushed, and
  the directory flushed, unless the last holds no record.
- `(map-commit-log function log &key (above 0))`: FUNCTION is called
  with the id, the kind and the body of each record whose id is above
  ABOVE, in order. `(commit-log-octets-above log id)` => their sum.
- `(commit-log-append log id body body-crc)` => the position after the
  record: the octets appended since the open, an integer. One
  `%posix-pwrite-octets` at the known end. A segment at or over
  `*log-segment-size*` is flushed and a new one begun first.
- `(commit-log-highest-id log)`, `(commit-log-position log)`,
  `(close-commit-log log &key (mark 0))`: flushes, retires as the open
  does, closes; a second call does nothing.
- `(record-crc body-crc kind id)` => the record's CRC: BODY-CRC
  continued over the kind and the id.

- [ ] **Step 1: Tests,** `commit-log-suite`, in a scratch directory of
  the run's parent, no graph:
  - `the-log-reads-what-was-appended`: 50 records of random bodies of 0
    to 3,000 octets, ids rising with gaps; close; open; the same ids
    and bodies, in order; `:above` leaves out the lower ones.
  - `the-log-is-cut-at-its-first-record-that-is-not-whole`: three
    records after ten; for every length from the start of the third
    last to the end, a copy cut to that length opens with the whole
    records before it and nothing after, and its file is that short;
    then one octet changed in each of the three in turn.
  - `a-damaged-earlier-segment-refuses`: two segments; an octet changed
    in the first signals `commit-log-damaged-error` naming it.
  - `nothing-is-read-beyond-the-end-a-successor-names`: octets added to
    the first of two segments by hand are not read.
  - `an-open-begins-a-segment-and-an-empty-one-is-used-again`: three
    opens without a record leave two files.
  - `a-record-larger-than-a-segment-is-one-record` with
    `*log-segment-size*` 4,096 and a body of 10,000.
  - `segments-below-the-mark-go-but-the-last`.
  - `a-log-in-doubt-does-not-open`: with the file `log-in-doubt`.
- [ ] **Step 2:** Run. Expected: the build fails.
- [ ] **Step 3:** Implement. Reading is by `%posix-pread-octets`
  through the reader's own descriptor.
- [ ] **Step 4:** The suite passes. With the cut's `%posix-ftruncate`
  left out, the second test fails; with the header's end ignored, the
  fourth.
- [ ] **Step 5:** Commit: `commit-log: segments, records and the reader (GH #10077)`.

### Task 4: The flush, and what fails

**Files:** `commit-log.lisp`, `conditions.lisp`,
`tests/commit-log-tests.lisp`.

**Interfaces, produces:**
- Conditions: `commit-not-durable` (transaction id, store, cause);
  `log-append-error` (cause): the commit is refused.
- `(commit-log-flush log)`: flushes now, in the caller's thread; for
  `:strict`, under the manager lock, and for the close.
- `(commit-log-await log position)`: returns once the log is flushed
  to POSITION. The first thread that needs a flush makes it, up to the
  position appended when it begins; the others wait on a condition
  variable. Signals `commit-not-durable` when the log stops.
- `(commit-log-flush-due log)`: one flush when something is unflushed;
  for the interval thread.
- `(commit-log-stopped-p log)` => NIL or the cause. Once stopped, an
  append signals `commit-not-durable`'s cause as `log-append-error`
  without writing, and the log's ON-STOP has been called.
- The records' octets are kept until a flush passes them.

**The rules, each a case of the model** (`docs/tla/README.md`):
- An append that fails: cut back to where the record began, flush,
  signal `log-append-error`. A cut that fails: stop; signal
  `commit-not-durable`. A flush of the cut that fails: a flush that
  fails.
- A flush that fails, wherever: write `log-in-doubt` (and flush the
  directory) before anything else; stop; wake every waiter with
  `commit-not-durable`; never flush that descriptor again. Then, in
  the log's WITH-LOCK: write the
  kept records to a new segment whose header names the flushed end of
  the old one, flush it and the directory, delete `log-in-doubt`. If
  that fails, the note stays.
- The flushed position never passes the appended one, and only rises.

- [ ] **Step 1: Tests.** Threads joined within 30 s. Faults by swapping
  `%posix-fdatasync`, `%posix-pwrite-octets`, `%posix-ftruncate` (the
  suite has `%af-call-swapping`).
  - `one-flush-serves-those-who-wait`: `%posix-fdatasync` held on a
    semaphore; 8 threads append and await; released, all return, and
    it was called at most 3 times.
  - `a-flush-counts-what-was-appended-when-it-began`: a record appended
    while a flush is held is not flushed when that flush ends: its
    await makes a second.
  - `a-full-disk-refuses-and-leaves-the-log-as-it-was`: a
    `%posix-pwrite-octets` that writes half and signals once:
    `log-append-error`, the file as long as before, the next append
    and a reopen fine.
  - `a-cut-that-fails-stops-the-log`: `commit-not-durable`; stopped;
    after a reopen the record is there if all of it was written, and
    not if half was.
  - `a-flush-that-fails-stops-the-log-and-writes-a-new-segment`: every
    waiter gets `commit-not-durable`; `log-in-doubt` is gone again; a
    reopen has every record; the old descriptor was flushed once.
  - `a-new-segment-that-fails-leaves-the-log-in-doubt`: a reopen
    signals `log-behind-data-error`.
  - `a-waiter-that-leaves-holds-nobody-up`: a thread interrupted in
    `commit-log-await` (as `%cs-from-outside` does); the next await
    returns.
  - `one-stopped-log-leaves-another-alone`: two logs.
- [ ] **Step 2:** Run. Expected: undefined functions.
- [ ] **Step 3:** Implement. The appended and the flushed position are
  each one word, read without the manager lock.
- [ ] **Step 4:** Pass. By turns leave out: the flush after the cut
  (no test of this task fails: task 7's power-loss test does); the note
  (the sixth fails); "when it began" (the second).
- [ ] **Step 5:** Commit: `commit-log: the shared flush, and a log that stops (GH #10077)`.

### Task 5: The commit and the open, on the log

The engine's core: the session's own, not a worker's.

**Files:** `graph-class.lisp`, `graph.lisp`, `transactions.lisp`,
`globals.lisp`, `allocator.lisp`, `tests/commit-durability-tests.lisp`.

**Interfaces, consumes** tasks 3 and 4. **Produces:**
- `(uses-commit-log-p graph)`: true for an instance of `graph` itself;
  NIL for `master-graph`, `slave-graph`, `peer-graph`, a memory graph,
  and any store while `wal-suppressed-p`.
- A store's `commit-log` (the open log or NIL).
- `+log-storage-version+` 4. `open-graph` accepts 3 and 4. A plain
  store at 3: its `.txn` files are settled as now
  (`recover-transactions`), then the version is written. `make-graph`
  of a plain store writes 4. Read `store-migration.lisp` first: its
  test fingerprints a store's files over an open.
- `(replay-commit-log graph)`: each record above the mark, in order,
  through `apply-transaction` as `%recover-transaction-file` binds it
  (`*count-replay*` with the last record as the newest), with limits
  held off. `crash-recovery-p` is true when there is such a record.
- `(stop-store graph cause)`: `accepting-p` becomes `:stopped`, which
  admits read pins and read snapshots as `:read-only` does
  (`pin-read-epoch`, `create-transaction`). The store gives it to its
  log as ON-STOP, and the manager lock as WITH-LOCK.
- `(await-durable tx)`: `commit-log-await` to the transaction's
  position when its level is `:flushed`.

**`%commit`, for a store with a log:**

| Step | |
|---|---|
| 1 | `assemble-tx-bytes`, and the body's CRC. No file |
| 2 | nothing: there is no older file |
| 3 to 6 | as now |
| 7 | `commit-log-append`, in `holding-off-interrupts`. `log-append-error` refuses; `withdraw-plan` as now |
| 8 | `apply-transaction`; its last write is the mark |
| 9 | the state becomes `:committed`; the lock is released |
| 10 | in `call-with-transaction`, after the loop and outside every lock: `await-durable`, then the hooks |

A transaction with no writes skips 7 and 10. On `commit-not-durable`:
no hooks, and `%log-skipped-hooks`' line; the log has stopped the
store by then.

- [ ] **Step 1: Tests,** `commit-durability-suite`:
  - `a-commit-is-in-the-log-and-on-the-disk-when-it-returns`: the
    flushed position is at or past the record's when `with-transaction`
    returns (`%posix-fdatasync` counted: at least one call).
  - `a-store-has-one-log-and-no-txn-file` after ten commits.
  - `a-transaction-that-only-reads-appends-nothing`: no flush call, the
    log's position unchanged.
  - `an-open-applies-the-record-above-the-mark`: a commit stopped by an
    error from `*after-apply-tx-writes-hook*`; the store closed; the
    open's `%cs-state` is the state after the commit.
  - `an-open-applies-nothing-at-or-below-the-mark`: a record's body
    changed by hand to another value, its CRC made right: the store
    reads as before.
  - `an-older-store-is-settled-and-stamped`: a version 3 store with a
    `.txn` file left opens with that transaction applied, version 4,
    no `.txn` file; a second open changes no file.
  - `a-master-keeps-its-files`: no `.vgl` file; version 3.
  - `a-refused-append-refuses-the-commit`: the store reads as before,
    by `%cs-state`, at once and after an open.
  - `a-stopped-store-takes-no-transaction-and-still-reads`.
  - `a-store-opens-after-a-stop` with every commit.
- [ ] **Step 2:** Run. Expected: FAILED, `.txn` files are there.
- [ ] **Step 3:** Implement. `finalize-tx-persistence` and
  `cleanup-transaction` keep their bodies for the other roles.
- [ ] **Step 4:** `commit-durability-suite`, `commit-steps-suite`,
  `commit-plan-suite`, `applied-flag-suite` and `mvcc-suite` pass; the
  tests of the last four that name a `.txn` file of a plain store are
  changed to its record, not weakened: list each in the commit message.
- [ ] **Step 5:** Commit: `A plain store commits to one log, and replays by the mark (GH #10077)`.

### Task 6: The three levels

**Files:** `transactions.lisp`, `graph-class.lisp`, `graph.lisp`,
`globals.lisp`, `package.lisp`, `tests/commit-durability-tests.lisp`.

**Interfaces, produces:**
- `make-graph` and `open-graph` take `:durability` (`:flushed`);
  `(graph-durability graph)`. Another value signals at the call.
- `with-transaction`'s spec may be a list of `:graph G` and
  `:durability L`, either or both; `()` and `(TM)` as now.
  `*durability*` (NIL: the store's) is bound for the body; the
  transaction keeps it.
- `(defvar *log-flush-interval* 0.005)`. A store with a log has one
  thread, started at its first `:relaxed` commit and ended by the
  close, that calls `commit-log-flush-due` every interval.
- `:strict`: `commit-log-flush` between steps 7 and 8.
- `:relaxed`: step 10 is skipped.

- [ ] **Step 1: Tests:**
  - `a-strict-commit-is-flushed-before-it-is-applied`:
    `*after-apply-tx-writes-hook*` sees the flushed position at the
    record's.
  - `a-strict-commit-flushes-those-before-it`: after two `:relaxed`
    ones with the interval at 60 s.
  - `a-relaxed-commit-returns-unflushed-and-is-flushed-in-time`: within
    1 s at the default interval.
  - `a-store-s-level-and-a-transaction-s`: each of the nine pairs.
  - `a-close-flushes-a-relaxed-commit`, and no thread of the store is
    alive after it.
  - `a-flush-that-fails-under-a-strict-commit`: `commit-not-durable`,
    nothing applied, the store stopped; after an open the commit is
    there.
  - `a-flush-that-fails-after-the-lock`: both waiting commits signal
    `commit-not-durable` and both are there after an open.
  - `a-level-that-is-not-one-signals`.
- [ ] **Step 2:** Run: FAILED. **Step 3:** Implement. **Step 4:** Pass.
- [ ] **Step 5:** Commit: `Three levels for a commit: strict, flushed, relaxed (GH #10077)`.

### Task 7: Old versions after the mark; the steps, the kills, a power loss

**Files:** `transactions.lisp`, `tests/commit-steps-tests.lisp`,
`tests/commit-kill.lisp`, `tests/commit-kill.sh`,
`tests/commit-durability-tests.lisp`.

Task 7 of `2026-12-24-commit-planned.md`, which waited for this:
`reap-old-versions` leaves `apply-transaction`; `%commit`, the replay
and `apply-transaction-file` call it after the mark, under the manager
lock, and log a failure.

- [ ] **Step 1: Tests.**
  - `a-failed-removal-of-old-versions-leaves-the-commit`.
  - `*cs-steps*` for a plain store: the append, the strict flush, the
    counts recorded, nodes, views, spatial, vectors, unique, ordered,
    counts set, the mark, the old versions, the release, the wait. An
    error, a limit, a warning and the end of the thread before each:
    before the append the state is as before, from it on as after.
    The other roles keep their lists.
  - `commit-kill.sh` takes `CK_LEVEL` and runs every step for each
    level; its check also reads the log: every id at or below the mark
    is applied, and the ids are those of the commits made.
  - `what-returned-is-below-the-flushed-position`: 8 writers, 2,000
    commits, levels mixed by thread; a sampler takes the set of ids
    that have returned at `:strict` or `:flushed`, then the flushed
    position, 500 times; each time a copy of `tx/` cut to that
    position holds every one of them, whole and in order.
  - `a-refused-record-is-not-on-the-disk`: after a refused append, a
    copy of the log cut to its flushed position does not hold it; with
    the flush after the cut left out this fails.
- [ ] **Step 2:** Run: FAILED. **Step 3:** Implement.
- [ ] **Step 4:** The suites of task 5, and `tests/commit-kill.sh` for
  the three levels: every round ok.
- [ ] **Step 5:** Commit: `The steps and the kills of a commit on the log (GH #10077)`.

### Task 8: Docs, the after, and the checks

- [ ] **Step 1:** `docs/commit-steps.md`: the steps for a store with a
  log beside those for the roles with files. `docs/tla/README.md`: the
  code each step is. `docs/architecture.md`: `tx/`'s files in the table
  under "On disk", and the commit path's figure (the `diagrams` skill).
  The manual: the levels, `commit-not-durable`, the stop, the stamp,
  and that no release yet says a store survives a power loss (spec,
  section 2). `CHANGELOG.md`: under a major version.
- [ ] **Step 2:** The bench of task 2, before and after by turns,
  three rounds, `WRITERS` 1, 4, 16, for each level. Into
  `docs/perf-baselines.md`, with the machine's alias. The production
  machine's run is Kevin's word.
- [ ] **Step 3:** `tests/coverage.sh`, `tests/coverage-report.py
  changed DIR experiment`: each line it lists gets a test or a reason.
  `tests/check-build-warnings.sh`. The main suite, once, on the final
  commit.
- [ ] **Step 4:** Commit; `Ready for review:` on #10077 with
  `git diff experiment...commit-log-10077`, what was not run (ECL, CCL,
  macOS's flush, Windows), and the choices above as they came out.
