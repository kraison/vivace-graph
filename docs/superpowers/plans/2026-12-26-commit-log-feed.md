# The Feed from the Commit Log: Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** approved by Kevin on 2026-12-27 with its ten choices, and
built in the session on `commit-log-feed-10078` on 2026-12-27.
How it came out differs in places: `docs/commit-steps.md` describes the
code, and the handoff on #10078 lists each decision taken on the way.
The largest: a store that has fed says so in `tx/log-feeds`, and keeps
its segments whatever role opens it (found by the review); a slave's
apply records its count plan (found by the kill tests); the tests make
an older engine's store with `*commits-to-files-p*`; the reader of the
feed (`map-peer-ops`) came with task 5, not task 6; and the before and
after were taken with the replication benches the repository had.

**Goal:** A master, a slave and a peer on disk record each commit in
the store's one log, and everything that leaves the process (a record
for a slave, a pull's state, the word that an op was taken, a device's
push) is read from that log at or below its flushed position (GH
#10078, unit 3 of #10085).

**Architecture:** `commit-log.lisp` learns to be read while it is
written: it knows the highest id that is flushed, hands out the records
up to an id, and wakes a reader when a flush ends. A master's session
reads from there instead of from a mailbox; a slave appends what it
receives before it applies it; a peer's commit writes one record of a
kind of its own, and a hub's pull, a re-home's acknowledgement and a
device's push each flush first. A memory graph keeps its `.txn` files
and replication logs until unit 4, so the files' feed stays beside the
log's, behind `commit-log`.

**Tech Stack:** Common Lisp (SBCL; CCL and ECL arms kept),
bordeaux-threads, usocket, FiveAM, Bash, TLA+.

**Spec:** `docs/superpowers/specs/2026-12-24-durable-commit-log-design.md`,
sections 4, 7 and 11 (tests 1, 3 and 5), and section 14, point 11. The
model is `docs/tla/Commit.tla`; `docs/tla/README.md` has its cases. The
steps as they are today: `docs/commit-steps.md`.

## What the model found

`Commit.tla` now has a slave with a log and a mark of its own, a
device's pull, and the acknowledgement of a pushed op. It confirms the
feed as section 7 had it: each rule fails when its step is left out
(`docs/tla/README.md`, the table's last rows). It added one rule the
spec did not have: **a slave whose apply fails takes nothing more until
it is opened again**; otherwise the next record's apply puts the mark
past the one that failed, and no open finishes it. That is the slave's
twin of the spec's point 10.

It does not cover: a slave's or a device's own disk, the steps inside a
slave's apply, a device's merge, more than one slave or device, and a
reader beside an append in the code (task 2's tests are for that).

## Choices to check

Mine, for Kevin to confirm or change. Each is also in the spec's
section 14, point 11.

1. **A peer's op is a record of its own kind**, laid out as its `.txn`
   file was: header and writes, then the op's identity, then its field
   stamps. The spec had the identity first. The identity is drawn under
   the manager's lock, so with it first the whole body would be summed
   there; and a store can hold records that are no ops (a compacted
   device holds its migration's; a store that was plain holds plain
   ones). The feed sends a peer's ops and nothing else. The wire is as
   it was.
2. **A slave waits for no flush, unless it is `:strict`.** Nothing
   returns to a caller on a slave. At `:flushed` and `:relaxed` the
   log's thread flushes within 5 ms; `:strict` flushes each record
   before it is applied, so nobody reads from a slave what its disk
   lacks. A wait for each record would hold a slave to 700 records a
   second on an ordinary SSD (a flush is 1.4 ms there, 0.12 ms on the
   production host), under what its master commits with four writers.
   As I recall them, not read again today: PostgreSQL's receiver
   flushes when no more input is waiting, and MySQL syncs its relay log
   every 10,000 events by default.
3. **A master sends from its log only.** The session's mailbox carries
   no transaction any more, only the word to shut down. A slave gets a
   commit once it is flushed: 0.12 ms later on the production host, up
   to 5 ms later on a `:relaxed` master.
4. **A master, a slave and a peer on disk get storage version 4** at
   their first open by this code, as a plain store did in unit 2. An
   older engine then refuses them. A memory peer changes in unit 4.
5. **An older store's `replication-*.log` files are read from this
   unit on**, before the log, for a slave or a device behind them: the
   spec had that in unit 5, and `experiment` has hubs with devices. No
   new one is written or made at an open. Unit 5 retires them.
6. **A master and a peer retire no segment until unit 5**, as their
   replication logs are never removed today. A slave retires its
   segments as a plain store does.
7. **A device flushes its log before it pushes**, and a hub before it
   answers a pull or acknowledges a push: one flush for each, also on a
   `:relaxed` store. If it fails, nothing is sent and the session ends.
8. **A slave whose store has stopped ends its thread** with the error,
   as a failed apply does today, and a pull is refused on a device that
   has stopped.
9. **The feed of a log in doubt stays at its flushed position.** What
   the log wrote again to a new segment is sent after the next open,
   which reads the segments from the directory. This answers the note
   on #10078.
10. **A peer records its op before the apply, and under the stop.** An
    error there now stops the store, and the next open finishes the
    commit from its record, in order. That is the third comment of
    #10045, whose test comes with task 5.

## Global Constraints

- Branch `commit-log-feed-10078`, in `.worktrees/commit-log-feed-10078`;
  one commit a task; no push. An image started there registers the
  worktree first (CLAUDE.md, "A worktree loads the main checkout's
  code").
- The wire does not change: the packets a slave or a device reads are
  today's, octet for octet, and `*replication-protocol-version*` and
  `*peer-protocol-version*` stay 2.
- A record's id is above every id in its log. A segment is 64 MiB
  (`*log-segment-size*`); `*log-flush-interval*` is 0.005 s.
- Record kinds: `+log-transaction+` is 1, `+log-peer-op+` is 2.
- Lisp: spaces only, 80 columns, terse comments that point here or to
  the spec. No host names in any file, message or issue.
- A function added to `posix.lisp` needs its twin in `win32.lisp`.
  Nothing renames or deletes a file that a stream has open.
- A test that swaps an engine function declaims it `notinline`. Test
  and helper names are new in `tests/`: this plan's helpers begin
  `%fd-`, its kill tests' variables `CK_`.
- No test is changed to pass. A test of the files' feed that no longer
  applies to a role on disk is moved to a memory peer or to an older
  store's leftover files, or its assertion is made about the log, and
  the commit message says which.
- Each fix is seen to fail with its line removed before it is trusted.
- Run before each commit: `tests/run-suite.sh` on the suites the task
  names. The full suite is CI's.

## Review Focus

1. **A slave that is far behind an idle master**: it is sent the whole
   backlog from the log, across segments, and then waits without
   polling the disk. Test in task 3.
2. **A store that changes role**: a plain store opened as a master
   feeds its plain records; a store opened as a peer never pushes a
   record that is no op. Tests in tasks 3 and 7.
3. **A session that is reading when the store closes or stops**: it
   ends, holds no descriptor of a segment, and the close does not wait
   on it for longer than a second. Test in task 3.
4. **A hub whose log is in doubt during a sync**: the device gets no
   answer and no acknowledgement, keeps its ops, and pushes them again
   after the hub is opened. Test in task 6.
5. **A device with ops that are appended and not yet flushed**: a purge
   and a compaction count them as unpushed. Test in task 7.

## Files

| File | For |
|---|---|
| `commit-log.lisp` | the flushed id, a record's kind and tail, the reader up to an id, the wait for a flush |
| `graph-class.lisp` | `uses-commit-log-p` for the roles |
| `graph.lisp` | no new replication log for a store with a commit log |
| `transactions.lisp` | a peer's commit and its record; the replay of a peer's op; segments kept for a feed |
| `transaction-streaming.lisp` | a master's session from the log; a slave's append and apply |
| `transaction-log-streaming.lisp` | left for the files' feed; `stream-logged-transactions` is called for an older store's logs |
| `peer-streaming.lisp` | `map-peer-ops`; the three flushes; the pull's lock |
| `tests/commit-log-tests.lisp`, `tests/commit-feed-tests.lisp` (new) | the reader; the feed by role |
| `tests/slave-connection-tests.lisp`, `tests/recovered-log-tests.lisp`, `tests/replicated-apply-tests.lisp`, `tests/peer-*-tests.lisp`, `tests/replication/` | moved to the log, each by the rule above |
| `tests/commit-kill.lisp`, `tests/commit-kill.sh`, `tests/commit-steps-tests.lisp` | the kills and the faults, by role |
| `docs/commit-steps.md`, `docs/tla/README.md`, `docs/architecture.md`, `docs/vivace-graph-v3-doc.org`, `docs/windows.md`, `tests/README.md`, `CLAUDE.md`, `CHANGELOG.md` | |

---

### Task 1: Who depends on the files' feed, and the before

**Files:** none in the repo; a comment on #10078.

- [ ] **Step 1: Search the consumers.** In every branch of the Lisp
  repos checked out on this machine, in fresh clones of the private
  consumers, and in GitHub's code search, look for:
  `replicate-transaction`, `broadcast-to-slaves`,
  `stream-transaction-to-slave`, `slave-session`, `mailbox` of a
  session, `replication-log-file`, `all-replication-logs`,
  `applicable-replication-logs`, `map-unpushed-ops`,
  `stream-peer-authored-ops`, `transaction-files`, `*.txn` and
  `replication-*.log` by name. None of them is exported.
- [ ] **Step 2: Post what was found on #10078**, with what each use
  gets after this unit, before any code changes.
- [ ] **Step 3: Record the before**, on this machine, named as what it
  is and not by its name: `tests/perf` has no case with a slave, so a
  script under `tests/perf/` (`feed-rate.lisp`) commits 8,000 small
  edits to a master with one connected slave, by 1, 4 and 16 writers,
  and reports commits a second and the seconds until the slave has the
  last; and pushes 2,000 ops from a device to a hub. Three rounds each.
  The numbers go on #10078. Task 9 runs it again, by turns with this
  commit.
- [ ] **Step 4: Commit** the script.

### Task 2: A log that is read while it is written

**Files:**
- Modify: `commit-log.lisp`
- Test: `tests/commit-log-tests.lisp`

**Interfaces:**
- Produces:
  - `+log-peer-op+`, 2.
  - `(commit-log-append log id body body-crc &key (kind
    +log-transaction+) tail)`: TAIL, an octet vector or NIL, follows
    BODY in the record; BODY-CRC is then the CRC-32C of BODY continued
    over TAIL. A record that is kept until its flush is kept with its
    tail, and written again with it.
  - `(commit-log-flushed-id log)`, `(commit-log-appended-id log)`: the
    highest id whose record is flushed, or appended whole. Each changes
    under the log's lock together with its position. After an open the
    flushed id is the highest id found.
  - `(map-commit-log function log &key (above 0) upto)`: FUNCTION with
    the id, the kind and the body (tail included) of each record with
    ABOVE < id <= UPTO, in order. UPTO NIL is all that the segments
    hold, for an open. Safe beside an append when UPTO is at or below
    the appended id.
  - `(commit-log-wait-flushed log id seconds)`: returns once the
    flushed id is above ID, or SECONDS have passed, or the log is in
    doubt or closed. => the flushed id. On SBCL it waits on the flush's
    condition; elsewhere it looks every 10 ms.

- [ ] **Step 1: Write the failing tests** in
  `tests/commit-log-tests.lisp`:
  - `the-flushed-id-follows-a-flush`: three appends, flushed id 0;
    after `commit-log-flush` it is the third id; an append more leaves
    it there and moves the appended id.
  - `an-open-finds-its-flushed-id`: close, open: both ids are the last.
  - `a-reader-stops-at-the-id-it-is-given`: `:upto` the second id of
    three gives two records; `:above` it gives the third.
  - `a-reader-beside-a-writer-sees-whole-records-only`: one thread
    appends 2,000 records of 1 to 4,096 octets and flushes every tenth;
    another calls `map-commit-log :upto (commit-log-flushed-id log)` in
    a loop and checks each body against its id. No error, no body that
    is not its id's, and the last pass has every flushed record.
  - `a-reader-goes-across-segments`: `*log-segment-size*` bound to 4096;
    40 records of 1,000 octets; a read from 0 has all 40 in order.
  - `a-record-keeps-its-kind-and-its-tail`: kind 2 with a tail reads
    back as kind 2 with body and tail joined; its CRC is checked by an
    open.
  - `a-tail-is-written-again-when-a-flush-fails`: a record with a tail,
    a flush that fails once (the helper of
    `commit-durability-tests.lisp`), close, open: the record is whole.
  - `a-log-in-doubt-keeps-its-flushed-id`: two flushed records, one
    more, a flush that fails: the flushed id is the second's, a read up
    to it has two records, and `commit-log-wait-flushed` returns at
    once.
  - `a-wait-ends-with-a-flush-and-with-its-time`: a wait of 5 s returns
    within 1 s of another thread's flush; a wait of 0.2 s with no flush
    returns after 0.2 s with the old id.
  - `a-cut-record-is-never-read`: an append that fails and is cut off
    (that file's failing-write helper): the appended id is as before.
- [ ] **Step 2: Run them, and see each fail**:
  `tests/run-suite.sh commit-log-suite`.
- [ ] **Step 3: Implement.** The two ids are set where `appended` and
  `flushed` are: a flush takes the appended id with its goal, in the
  same hold of the lock, and counts to both. A reader takes the list of
  segments and each one's end under the lock, then reads without it and
  stops at the first id above UPTO.
- [ ] **Step 4: Run the suite, and `commit-durability-suite`**: green.
- [ ] **Step 5: Remove the hold that pairs the id with its position**
  (set the appended id outside the lock) and see
  `a-reader-beside-a-writer-sees-whole-records-only` fail in 20 runs;
  put it back.
- [ ] **Step 6: Commit.**

### Task 3: A master sends from its log

**Files:**
- Modify: `graph-class.lisp`, `graph.lisp`, `transactions.lisp`,
  `transaction-streaming.lisp`
- Test: `tests/commit-feed-tests.lisp` (new, suite `commit-feed-suite`
  under the main suite, registered in `graph-db.asd` after
  `commit-durability-tests`), `tests/slave-connection-tests.lisp`,
  `tests/recovered-log-tests.lisp`, `tests/replication/`

**Interfaces:**
- Consumes: task 2's.
- Produces:
  - `uses-commit-log-p` is true of a `master-graph`.
  - `(feeds-from-log-p graph)`: true when GRAPH has a commit log and
    `journals-own-feed-p`. Its segments are not retired:
    `open-store-log` and `close-store-log` pass mark 0 for it.
  - `(record-packets-end body)`: the offset in a record's body where
    its header and writes end, from the header's write size.
  - `(send-log-record socket id body)`: write BODY's packets to SOCKET
    with ID in the header (a copy; the log's has 0).
  - `(stream-log-records graph session)`: send SESSION each record of
    GRAPH's log above its `highest-transaction-id`, up to the flushed
    id, and set that slot as it goes. => how many.

- [ ] **Step 1: Write the failing tests** in
  `tests/commit-feed-tests.lisp`, with a master and a slave in one
  image as `tests/slave-connection-tests.lisp` makes them:
  - `a-master-has-one-log-and-no-other-file`: after three commits `tx/`
    of a new master holds segments and no `.txn`, `.committed` or
    `replication-*.log` file; its heap says storage version 4.
  - `nothing-is-sent-before-it-is-flushed` (the spec's test 5): the
    log's flush held by swapping `%posix-fdatasync` for a function that
    waits on a semaphore, on a `:relaxed` master; a commit returns; for
    0.5 s the slave has nothing; the semaphore is signalled and the
    slave has the node within 5 s.
  - `a-slave-far-behind-gets-the-backlog-across-segments`:
    `*log-segment-size*` 4096, 200 commits before the slave starts; it
    ends with all 200, each once, in order; `%posix-pread-octets` is
    then not called by the session during an idle second (counted by a
    swap).
  - `a-slave-gets-what-a-killed-master-left`: a master whose last
    commit's record is unflushed (`:relaxed`, the flusher held) is left
    as a kill leaves it (`leave-last-commit-to-replay`'s way, in
    `tests/suite.lisp`); opened with `:if-not-closed :recover`, its
    slave gets that commit.
  - `an-older-store-s-replication-logs-are-sent-first`: a fixture made
    from a master's first three records: their packets, with their ids
    in the headers, written to `tx/replication-<the first id>.log`
    (`%rl-write-file`), and the segments deleted from the closed store.
    Opened, with two commits more: a slave from 0 gets five, in order;
    a slave from the second gets three.
  - `an-older-master-s-leftover-file-reaches-its-slave`: the same
    fixture with a fourth transaction left as a `.txn` file
    (`%rl-write-txn`) that no replication log holds: the open applies
    it, and a slave from 0 gets four, then this engine's commits.
  - `a-plain-store-s-records-feed-its-slaves`: three commits as a plain
    store, opened as a master: a slave whose mark is the first gets the
    other two.
  - `a-master-in-doubt-sends-what-was-flushed-and-no-more`: two flushed
    commits, a flush that fails once on the third: the slave has two;
    after a close and an open it has three.
  - `a-session-ends-with-its-store`: `close-graph` on a master with a
    connected, idle slave returns within 2 s, and no descriptor of a
    segment is open afterwards (`/proc/self/fd` on Linux; skipped
    elsewhere, and the test says so).
  - `a-commit-reaches-a-slave-at-each-level`: `:strict`, `:flushed`,
    `:relaxed`: within 5 s.
- [ ] **Step 2: Run them, and see each fail.**
- [ ] **Step 3: Implement.** `make-slave-session-handler` calls
  `stream-logged-transactions` once, for an older store's logs, then
  loops: `stream-log-records`, then `commit-log-wait-flushed` for a
  second at most, until replication stops, the pipe breaks or
  `:shutdown` is in the mailbox. `apply-transaction`'s `:after` method
  for a master and `replicate-transaction` go. `init-replication-log`
  makes no file for a store that has a commit log. A master's commit
  takes `%commit`'s log path as it is.
- [ ] **Step 4: Move the tests of the files' feed** in
  `tests/slave-connection-tests.lisp`, `tests/recovered-log-tests.lisp`,
  `tests/disk-room-tests.lisp`, `tests/detach-tests.lisp` and
  `tests/replication/master.lisp`, one by one, by the rule in Global
  Constraints. List each in the commit message with where it went.
- [ ] **Step 5: Run** `commit-feed-suite`, `slave-connection-suite`,
  the suites of the files touched, and `tests/replication-runs.sh`:
  green.
- [ ] **Step 6: Mutations.** Read up to the appended id instead of the
  flushed one: `nothing-is-sent-before-it-is-flushed` fails. Leave out
  the older logs: its test fails. Put each back.
- [ ] **Step 7: Commit.**

### Task 4: A slave keeps a log

**Files:**
- Modify: `graph-class.lisp`, `transaction-streaming.lisp`,
  `transactions.lisp`
- Test: `tests/commit-feed-tests.lisp`,
  `tests/replicated-apply-tests.lisp`

**Interfaces:**
- Consumes: `commit-log-append`, `commit-log-flush`,
  `commit-log-flush-soon`, `load-tx-octets`, `stop-store`,
  `check-store-not-stopped`.
- Produces:
  - `uses-commit-log-p` is true of a `slave-graph`.
  - `(receive-record socket graph)` => the id and the body: the header
    packet and its write packets, joined as they came. Nothing is
    written.
  - `(apply-received-record graph id body)` => true when it was
    applied, NIL for an id at or below the mark or the log's highest.
    Under the manager's lock, with interrupts held off from the append:
    refuse a stopped store; ask for disk room; append (kind 1);
    `:strict`: flush; apply as `apply-replicated-transaction` does;
    the mark is the apply's last write. An error after the append stops
    the store and is signalled. After the lock, at the other levels:
    `commit-log-flush-soon`. (Today's apply on a slave holds no manager
    lock. The log needs it: what a failed flush writes again is written
    with appends kept out by that lock.)

- [ ] **Step 1: Write the failing tests:**
  - `a-slave-has-one-log-with-its-master-s-ids`: after three commits
    the slave's `tx/` holds segments only, and its log's ids are the
    master's.
  - `a-slave-killed-before-its-apply-finishes-at-its-open`:
    `apply-transaction` swapped to signal on the slave for the second
    record, the slave's store left as a kill leaves it, opened: it has
    both, and its mark is the second id.
  - `a-slave-whose-apply-fails-takes-no-more` (the model's rule): the
    same swap, left in place for one call; the master commits a third;
    the slave's thread has ended with the error, its log holds two
    records, its mark is the first id, and `(store-stopped slave)` is
    true. Closed and opened and started again, it has all three.
  - `a-slave-drops-a-record-it-has`: `apply-received-record` called
    twice with one record: the second call returns NIL and the log
    holds one.
  - `a-strict-slave-flushes-before-it-applies`: flushes held as in
    task 3; the record is in the slave's log and no reader finds the
    node until the flush is let through.
  - `a-slave-s-filter-holds-at-its-replay`: a slave with a
    `:replication-filter`, left as a kill leaves it after an append:
    the open applies what the filter lets through and no more.
  - `a-slave-without-room-connects-again`: `check-disk-room` swapped
    to signal once: nothing is appended, the connection ends, and the
    slave has the record after its next connection.
  - `a-slave-retires-its-segments`: 40 records at a segment size of
    4096, close, open: one segment holds records, and the mark is the
    last id.
- [ ] **Step 2: Run them, and see each fail.**
- [ ] **Step 3: Implement.** `follow-master` calls `receive-record`
  and `apply-received-record`; `stream-transaction-to-disk`,
  `receive-transaction` and the slave's use of `apply-transaction-file`
  go. A stopped store and a failed apply end the slave's thread
  with the error (`store-not-accepting-error` joins what
  `follow-master` signals). No room on the disk and an append that was
  refused end the connection only, and the slave connects again, as
  `tests/disk-room-tests.lisp` has it for the room.
- [ ] **Step 4: Move the tests** of `tests/replicated-apply-tests.lisp`
  and the slave's in `tests/applied-flag-tests.lisp`, by the rule.
- [ ] **Step 5: Run** the suites touched and
  `tests/replication-runs.sh`: green.
- [ ] **Step 6: Mutations.** Leave out the check for a stopped store:
  `a-slave-whose-apply-fails-takes-no-more` fails with a mark at the
  third id. Compare with the mark alone: `a-slave-drops-a-record-it-has`
  is still green, so add to it the case of a record above the mark and
  in the log (appended, apply swapped away), and see that fail.
- [ ] **Step 7: Commit.**

### Task 5: A peer's commit is one record

**Files:**
- Modify: `graph-class.lisp`, `transactions.lisp`
- Test: `tests/commit-feed-tests.lisp`, `tests/peer-recovery-tests.lisp`,
  `tests/peer-stamps-tests.lisp`

**Interfaces:**
- Consumes: `commit-log-append` with `:kind` and `:tail`;
  `commit-op-identity`, `op-identity-packet`, `op-stamp-changes`,
  `peer-record`, `record-peer-conflicts`, `record-committed-op`.
- Produces:
  - `uses-commit-log-p` is true of a `peer-graph`; a
    `memory-graph-mixin`'s method still says no.
  - A peer's record: kind `+log-peer-op+`; body, `(bytes tx)`; tail,
    the identity packet (51 octets) then the stamps' `peer-record`.
  - `(load-peer-tail body)` => the op, `(op-id origin lamport)`, and
    its stamp changes, read from where `record-packets-end` says.
  - `%replay-record` takes the kind: for a peer's op it binds
    `*peer-rehome-op*` to the op, applies the stamp changes, records
    the op as applied unless it is, and applies the transaction, as
    `%recover-transaction-file` does for a file.
  - The order under the lock, from step 7 of `docs/commit-steps.md`:
    draw the identity; record the conflicts; append; `:strict`: flush;
    `record-committed-op`; apply. An error after the append stops the
    store.

- [ ] **Step 1: Write the failing tests:**
  - `a-peer-on-disk-has-one-log`: a hub and a device after two commits
    each: segments only; each record is kind 2 and ends in an identity
    whose origin is the store's.
  - `a-memory-peer-keeps-its-files`: its `tx/` holds `.txn` files and a
    replication log, as before.
  - `a-peer-s-op-is-applied-whole-at-an-open`: a device whose last
    commit is left to replay: after the open the node, its field
    stamps and `op-applied-p` of its op are all there, and the node's
    origin is the device's.
  - `a-re-homed-op-keeps-its-author-at-a-replay`: the same on a hub,
    for an op re-homed from a device: the record's identity and the
    stamps are the author's.
  - `a-peer-that-cannot-record-its-op-stops` (#10045, third comment):
    `record-committed-op` swapped to signal on a device: the caller
    gets the error, a later commit is refused
    (`store-not-accepting-error`), and after a close and an open the
    store has the transaction, a sync gives the hub the op once, and a
    commit to the same node after that keeps its value across another
    open.
  - `an-older-peer-s-leftover-file-is-applied-whole`: a device's
    `.txn` file of the old layout, left in a store with no segment: the
    open applies it with its stamps and its op, stamps the store, and
    the next commit is a record.
  - `a-refused-peer-commit-leaves-no-record`: an append that fails: the
    log is as before, and the conflicts recorded for the op are the
    only thing left (as today, before the rename).
- [ ] **Step 2: Run them, and see each fail.**
- [ ] **Step 3: Implement.** The CRC of `(bytes tx)` is taken before
  the lock, as for a plain store, and continued over the tail under it.
- [ ] **Step 4: Move the tests** of `tests/peer-recovery-tests.lisp`,
  `tests/peer-stamps-tests.lisp`, `tests/peer-purged-commit-tests.lisp`
  and `tests/peer-clock-tests.lisp` that read a disk peer's `.txn` or
  replication log, by the rule: to a memory peer where the files are
  the point, to the log where the behaviour is.
- [ ] **Step 5: Run** the peer suites and `commit-durability-suite`:
  green.
- [ ] **Step 6: Mutations.** `record-committed-op` after the apply:
  `a-peer-s-op-is-applied-whole-at-an-open` must fail when the kill is
  put between the two (add that case if it does not). The replay
  without the stamps: the same test fails.
- [ ] **Step 7: Commit.**

### Task 6: A hub answers from its log, after a flush

**Files:**
- Modify: `peer-streaming.lisp`
- Test: `tests/commit-feed-tests.lisp`, `tests/peer-rehome-tests.lisp`,
  `tests/peer-replication*/`

**Interfaces:**
- Produces:
  - `(map-peer-ops function graph &key (above 0) upto)`: FUNCTION with
    the identity packet, the header packet with its id in it, and the
    list of write packets of each authored op of GRAPH's feed with
    ABOVE < id <= UPTO, in order: from an older store's replication
    logs first, then from the log's records of kind 2. UPTO NIL is the
    flushed id; `:appended` is all that is appended. A store without a
    commit log reads its replication logs, as now.
  - `(flush-feed graph)`: flush GRAPH's commit log to all that is
    appended, when it has one. Signals `commit-not-durable`.
  - `stream-peer-authored-ops` keeps its arguments and its filter, and
    reads through `map-peer-ops`.

- [ ] **Step 1: Write the failing tests:**
  - `a-pull-waits-for-the-log-s-flush`: a `:relaxed` hub with flushes
    held; a commit returns; a device's sync gets no packet for 0.5 s;
    with the flush let through it ends with the node.
  - `a-pull-s-frontier-is-on-the-disk`: after any pull, the hub's
    flushed id is at or above the cursor the device was given.
  - `an-op-is-flushed-before-it-is-acknowledged`: a `:relaxed` hub with
    flushes held; a device pushes one op; no `:push-ack` arrives for
    0.5 s, though the op is applied on the hub; let through, the ack
    arrives.
  - `a-hub-in-doubt-acknowledges-nothing`: the hub's flush fails during
    the push: the session ends, the device's push-ack is unchanged, and
    after the hub is closed and opened a sync gives it the op once.
  - `a-held-node-s-edits-come-from-the-log`: a device holding a node;
    three edits on the hub; the pull streams three ops with ids up to
    the frontier and none above it.
  - `an-older-hub-s-feed-is-read-first`: as task 3's fixture, for a
    peer's replication log with identities.
- [ ] **Step 2: Run them, and see each fail.**
- [ ] **Step 3: Implement.** `serve-pull` calls `flush-feed` once it
  has its frontier and before the first packet; `peer-receive-push`
  calls it before it sets the device's push-ack and writes the
  acknowledgement.
- [ ] **Step 4: Move** `tests/peer-rehome-tests.lisp`'s reader of the
  feed to `map-peer-ops`.
- [ ] **Step 5: Run** the peer suites: green.
- [ ] **Step 6: Mutations.** Each `flush-feed` removed in turn: its
  test fails.
- [ ] **Step 7: Commit.**

### Task 7: A device pushes what is flushed

**Files:**
- Modify: `peer-streaming.lisp`
- Test: `tests/commit-feed-tests.lisp`, `tests/peer-unpushed-tests.lisp`,
  `tests/peer-compact-tests.lisp`

**Interfaces:**
- Consumes: `map-peer-ops`, `flush-feed`.
- Produces: `map-unpushed-ops (fn graph &key upto)` reads through
  `map-peer-ops` above the push-ack; `peer-push-phase` flushes first
  and pushes up to the flushed id; `compact-device`, `unpushed-node-ids`
  and `make-unpushed-test` pass `:appended`, and the last goes by the
  log's position where it went by the replication log's size.
  `with-pull-lock` refuses a stopped store.

- [ ] **Step 1: Write the failing tests:**
  - `a-device-pushes-nothing-its-disk-lacks`: a `:relaxed` device with
    flushes held; one op; a sync sends no op packet for 0.5 s; let
    through, the hub has the op.
  - `an-unflushed-op-is-still-unpushed`: with flushes held,
    `compact-device` refuses with one op to push, and
    `unpushed-node-ids` has its node.
  - `a-compacted-device-pushes-nothing`: after `compact-device` and an
    open, `map-unpushed-ops` calls its function for no record, though
    the log holds the migration's; a new op is pushed once.
  - `a-store-that-was-plain-pushes-its-ops-only`: two commits as a
    plain store, opened as a device, one commit: one op to push.
  - `a-stopped-device-refuses-a-pull`: a device stopped as in task 5:
    a sync's pulled writes are not applied, and its pull cursor stays.
- [ ] **Step 2: Run them, and see each fail.**
- [ ] **Step 3: Implement.**
- [ ] **Step 4: Run** the peer suites, `tests/peer-replication*`:
  green.
- [ ] **Step 5: Mutations.** The device's `flush-feed` removed: its
  test fails. `:appended` replaced by the default in
  `unpushed-node-ids`: `an-unflushed-op-is-still-unpushed` fails.
- [ ] **Step 6: Commit.**

### Task 8: A kill at every step, by role, and a power loss

**Files:**
- Modify: `tests/commit-kill.lisp`, `tests/commit-kill.sh`,
  `tests/commit-steps-tests.lisp`, `tests/commit-durability-tests.lisp`
- Test: the same

- [ ] **Step 1: `CK_ROLE`**, `plain` (the default), `master`, `slave`,
  `hub` or `device`, beside `CK_LEVEL`. A master's, a hub's and a
  device's rounds are a plain store's, with the peer's own step
  (`record-committed-op`) added for the last two; the check also reads
  a peer's stamps and `op-applied-p`. A slave's rounds stop
  `apply-received-record` before its append, before its flush when
  `:strict`, and before each step of its apply; the writer process
  holds the master and the slave, and the check opens the slave's
  store alone.
- [ ] **Step 2: Run** `CK_ROLE=$r CK_LEVEL=$l tests/commit-kill.sh` for
  the four roles and the three levels: every round's state is the one
  wanted, and `log=ok`.
- [ ] **Step 3: The faults by role** in
  `tests/commit-steps-tests.lisp`: its fixtures for a master, a slave
  and a peer now have a log; a fault, a time limit and the end of the
  thread before each step leave the store as its table in
  `docs/commit-steps.md` says.
- [ ] **Step 4: A power loss** (the spec's test 3, for the feed), in
  `tests/commit-durability-tests.lisp`:
  `nothing-was-sent-that-a-power-loss-takes`: a `:relaxed` master with
  a slave, and a `:relaxed` hub with a device, 200 commits by four
  threads while a thread records the flushed position every
  millisecond; at each recorded position the log is cut there in a
  copy (the helper of `what-returned-is-below-the-flushed-position`),
  and every id the slave had by then, and the device's cursor, is in
  the copy.
- [ ] **Step 5: Mutation.** With task 3's reader set to the appended
  id, step 4's test fails. Put it back.
- [ ] **Step 6: Commit.**

### Task 9: Docs, coverage, the after, Windows

**Files:** the documents of the Files table; `tests/perf/feed-rate.lisp`

- [ ] **Step 1: `docs/commit-steps.md`**: the first table is a memory
  graph's alone; the second gains a peer's step and the slave's column;
  "The locks of step 8" loses the replication log's lock for a store
  on disk.
- [ ] **Step 2: `docs/architecture.md`**, with the `diagrams` skill:
  the files of `tx/` by role; the threads (a session reads the log and
  waits on its flush; a slave's thread appends); the commit path.
- [ ] **Step 3: The manual** (`docs/vivace-graph-v3-doc.org`): chapter
  16 (what a slave and a device are sent, and when; a slave's levels;
  what an older store keeps), chapter 5's table of levels for a slave.
  `tests/README.md`, `docs/windows.md`, `docs/tla/README.md`'s table of
  steps and code, CLAUDE.md's lines on `.txn` tricks and on the roles
  that keep files, `CHANGELOG.md`.
- [ ] **Step 4: Coverage.** `tests/coverage.sh`, then
  `tests/coverage-report.py changed DIR experiment`: each line it lists
  gets a test or a reason in the handoff. The ways in, each with its
  test named in the handoff: the five roles, each made, opened clean,
  opened after a kill, and opened from another role; the three levels;
  an older store's files and the log as the feed's source; a memory
  peer.
- [ ] **Step 5: The after**: task 1's script, by turns with the commit
  before this branch, three rounds each; the table goes on #10078.
- [ ] **Step 6: Windows.** `tests/windows.sh` on a Windows machine for
  the main suite's files touched here and `tests/replication-runs.sh`:
  a second handle reads a segment that is open for appending. Without
  a machine at hand, the handoff says so, and the push waits for it.
- [ ] **Step 7: Issues.** #10078: the handoff, `Ready for review:`.
  #10045: the third comment's test is in, and what is left. #10080: a
  slave that is behind a retired segment gets no error today (a
  segment's number is above every id before it, so the feed can tell);
  the older logs are already read. #10079: the files' feed that stays
  for a memory peer.
- [ ] **Step 8: Commit.**
