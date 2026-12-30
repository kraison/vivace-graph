# Retiring Segments, and the Stamp on an Image: Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** A log that feeds lets go of segments its readers no longer
need, tells a reader that is behind, and a memory graph's image makes
an older engine refuse it (#10080, unit 5 of #10085).

**Architecture:** The commit log learns where it starts (from its
oldest segment's header) and retires with a size to keep; its own
thread does the retiring. A store names its readers in one list under
one lock, which a retirement holds, so a reader is judged and taken on
against a log that does not move. A slave behind the start is refused
through an added handshake key; a device behind it is answered as a
full resync. Both image formats begin with the native magic and a new
version.

**Tech Stack:** Common Lisp (SBCL first; `#+ccl`, `#+ecl` arms kept),
FiveAM, TLA+ (`docs/tla/Commit.tla`, already extended and checked).

**Spec:** `docs/superpowers/specs/2026-12-24-durable-commit-log-design.md`,
sections 4, 9 and 17, and section 14, point 14.

**Status:** approved by Kevin, 2026-12-30 ("Proceed with Unit 5"),
with the choices below; built in the session
(superpowers:executing-plans). The model is done (`docs/tla/README.md`); what
it found of a pull's frontier (the spec's section 17, "The model")
changes no code; task 4 has one test for it.

**Built, 2026-12-30**: tasks 1 to 6, each with its mutants killed, then
one review of the whole branch by a fresh reviewer. What that found is
at the end of this plan.

## Global Constraints

- Lisp: spaces only, 80 columns, terse comments that point to the
  spec or the issue.
- No host names in any file, commit message or issue text; the
  machines are "the development machine" or their aliases.
- Never weaken a test. Each fix's test is seen to fail with the fix
  removed (the mutants named in each task).
- One SBCL build of this tree at a time. Run only the suites named;
  CI runs the whole suite.
- The peer wire and `*peer-protocol-version*` do not change. The
  master's wire gains one handshake key and no version.
- A function added to `posix.lisp` has its twin in `win32.lisp`. A
  store's files are deleted with `%delete-file`.
- A test that swaps an engine function needs it `notinline`.
- FiveAM names are shared by a suite's files: grep before naming.
- Before the push: `tests/windows.sh` on a Windows host for the
  suites touched (files are deleted beside readers here), the
  coverage of the changed lines, `tests/check-build-warnings.sh`.

## Choices (mine; Kevin confirmed them with the plan, 2026-12-30)

1. **A hub keeps a size for devices that are away**
   (`*log-keep-size*`, 256 MiB; `:log-keep-size` for a store, `nil`
   for every segment). A device that is away keeps nothing beyond it.
2. **A master keeps every segment unless it is given a size.** A
   slave behind the log's start is refused, and nothing makes a slave
   from a copy of its master at a known place in the log (#10099,
   filed with this plan). A device behind is sent its scope.
3. **The log's start is read from the oldest segment's header**, not
   from a file of its own.
4. **A device's log goes by its push-ack**, with no size kept.
5. **A store that has fed, opened in a role that does not feed,
   retires nothing**, as now.
6. **The image's stamp** is the native magic and versions 10 (native)
   and 11 (cl-store); `make-memory-graph` writes an image; the first
   open of an unstamped image writes it again.
7. **An open reads a segment in one piece** (task 2), since the size
   kept is read at every open: 11.5 s for 256 MiB of small records as
   built. If it gains less than a factor of three, the default size
   goes to Kevin again before task 3.

## Review Focus

- **A reader that connects while the log's thread retires**: it is
  judged and listed in one hold of the readers' lock, and a retirement
  holds that lock from its floor to its last delete (task 3's
  `a-reader-taken-on-beside-a-retirement-has-its-records`).
- **Windows: a segment that a reader has open is not deleted** and
  must not stop the retirement for good, nor leave a hole: the oldest
  first, and stop at the first that will not go (task 1's
  `a-segment-that-will-not-go-keeps-those-after-it`; the Windows run).
- **A device with an op of its own to push for a node, behind the
  log's start**: it puts that node's create off, and must get the
  node again (task 4's `a-create-put-off-in-a-whole-pull-is-sent-again`;
  the real pair in `tests/replication-runs.sh`).
- **A slave exactly at the log's start** is not behind (task 4's
  `a-slave-at-the-log-s-start-is-fed`).
- **A size of 0, of `nil`, and one smaller than a segment** (task 1).
- **A store that fed, opened plain, then as a master again** keeps
  its segments through the plain open (task 3).
- **A memory hub's checkpoint beside a pull that is being answered**
  (task 3's `a-memory-hub-s-checkpoint-keeps-what-a-pull-reads`).
- **An image of an engine before the log, and one of `experiment`
  before this unit** (version 9, the bare cl-store list) still open
  (task 5).
- **A hub whose mark outlived its record in a power loss**: a pull's
  frontier may be that mark, and the id must not be given again (the
  model's `low`; task 4's
  `an-id-is-drawn-above-a-mark-with-no-record`).

---

### Task 1: The log knows where it starts, and retires with a size

**Files:**
- Modify: `commit-log.lisp`, `globals.lisp` (`*log-keep-size*`)
- Test: `tests/commit-log-tests.lisp`

**Interfaces:**
- Produces:
  - `(log-segment-lowest segment)`: the id of its first record, or 0.
  - `(commit-log-starts-above log)` => the id below which a reader
    would miss a record: 0 for a log whose first segment was never
    preceded; else `(min (1- number) (1- lowest))` of the oldest
    segment, `lowest` left out when it has no record.
  - `(open-commit-log directory &key mark above keep with-lock on-stop
    retire)`: `above`, an id: a log made here gets its first segment
    numbered `(1+ above)`. `keep`, octets or `nil` (retire nothing),
    for the open's own retirement. `retire`, a function of no
    arguments => `(values mark keep)` or `nil`: what the log's thread
    calls.
  - `(commit-log-retire log mark &key (keep 0))` => how many went.
    The oldest goes while it is not the last, holds nothing above
    `mark`, and the segments after it that hold nothing above `mark`
    have `keep` octets or more. `keep` `nil`: none.
  - `(close-commit-log log &key (mark 0) (keep 0))`.
  - `(commit-log-retire-soon log)`: the log's thread calls `retire`
    and retires, soon; a second call before it has is one.
  - `%roll-segment` ends with `commit-log-retire-soon`.
  - `map-commit-log` signals `commit-log-segment-gone-error` (slot
    `segment`, the number) when `from` names a segment the log no
    longer has, where it read on from the oldest.
- Consumes: nothing new.

- [ ] **Step 1: Write the failing tests** in `tests/commit-log-tests.lisp`:
  - `a-log-says-where-it-starts`: a new log: 0. After records 1..9 in
    three segments (`*log-segment-size*` bound small) and
    `(commit-log-retire log 9)`: the highest id of the segments that
    went. After a close and an open: the same.
  - `a-log-made-for-a-store-with-a-mark-starts-there`:
    `(open-commit-log dir :above 41)` in an empty directory, one
    record 42: `commit-log-starts-above` is 41, also after an open.
  - `a-stopped-log-s-segment-starts-at-its-first-record`: fail a
    flush (`%lg-call-with-flushes`, `%lg-failing-flush-of`), let the
    log write its unflushed
    records again, retire the segments before: the start is the id
    before the first record written again.
  - `a-size-is-kept-below-the-mark`: six segments of about 1 KiB,
    mark at the last id: `:keep 0` leaves one; `:keep 2500` leaves
    the last and those before it that hold 2,500 octets; `:keep nil`
    leaves six; a `keep` larger than the log leaves six.
  - `a-segment-that-will-not-go-keeps-those-after-it`: swap
    `%delete-file` to signal for the second segment: one went, the
    rest are there, and the log opens.
  - `the-log-s-thread-retires`: `:retire` returning `(values 9 0)`,
    `commit-log-retire-soon`: within a second one segment is left;
    with `:retire` returning `nil`, none goes.
  - `a-roll-asks-for-a-retirement`: `:retire` counts its calls; an
    append that rolls makes one, an append that does not, none.
  - `a-read-from-a-segment-that-went-signals`: take a place with
    `map-commit-log`, retire that segment, read on `:from` it:
    `commit-log-segment-gone-error`.

- [ ] **Step 2: Run them and see them fail**

Run: `tests/run-suite.sh commit-log-suite`
Expected: the eight new tests fail (undefined function, unknown
keyword); the suite's other 341 checks pass.

- [ ] **Step 3: Implement** the interfaces above. The thread is the
  one `commit-log-flush-soon` starts: `%flusher-loop` takes a
  `retire-wanted` flag beside `flush-wanted`, and a call for a
  retirement alone waits for no flush interval. A retirement by the
  thread holds the log's lock only around each delete, as
  `commit-log-retire` does now.

- [ ] **Step 4: Run and see them pass**

Run: `tests/run-suite.sh commit-log-suite`
Expected: all pass.

- [ ] **Step 5: Mutants**, each seen to fail a named test, then put
  back: `commit-log-starts-above` returning `(1- number)` alone
  (`a-stopped-log-s-segment-starts-at-its-first-record`); the keep
  size ignored (`a-size-is-kept-below-the-mark`); the delete's error
  swallowed and the loop going on
  (`a-segment-that-will-not-go-keeps-those-after-it`); `from` falling
  back to the oldest (`a-read-from-a-segment-that-went-signals`).

- [ ] **Step 6: Commit** `commit-log.lisp`, `globals.lisp`,
  `tests/commit-log-tests.lisp`.

### Task 2: An open reads a segment in one piece

**Files:**
- Modify: `commit-log.lisp` (`%scan-segment`, `%log-read` callers)
- Create: `tests/perf/log-open-rate.lisp` (`bench-log-open`), wired in
  `graph-db.asd` and `tests/perf/run-bench.sh`
- Test: `tests/commit-log-tests.lisp`

**Interfaces:**
- Produces: `%scan-segment` with its arguments and values unchanged,
  reading the segment in pieces of `*log-read-size*` octets (1 MiB)
  and checking each record in the piece; a record longer than a piece
  is read alone. `bench-log-open`: seconds to `open-commit-log` 64 MiB
  of 150-octet and of 1,000-octet records.
- Consumes: nothing new.

- [ ] **Step 1: The before**: `bench-log-open` on this branch before
  the change, three rounds, on the development machine; note the
  load.
- [ ] **Step 2: Write the failing test**
  `a-record-across-two-pieces-is-read-whole`: `*log-read-size*` bound
  to 64, records of 10 to 300 octets: every record comes back equal,
  from `map-commit-log` and at an open, and a log cut at each octet
  of its last record opens at the record before (the existing cut
  tests run with that binding too).
- [ ] **Step 3: Run**: `tests/run-suite.sh commit-log-suite`.
  Expected: the new test fails on the unbound variable.
- [ ] **Step 4: Implement.**
- [ ] **Step 5: Run**: `tests/run-suite.sh commit-log-suite`, then
  `commit-feed-suite`, `peer-feed-suite`, `memory-log-suite`.
  Expected: all pass.
- [ ] **Step 6: The after**, by turns with the before (a second
  worktree at the commit before, its own FASL cache), three rounds
  each. Record both in `docs/perf-baselines.md` under #10080. Less
  than a factor of three: stop and ask Kevin about the default size.
- [ ] **Step 7: Mutant**: a piece's last partial record dropped in
  place of read again (`a-record-across-two-pieces-is-read-whole`).
- [ ] **Step 8: Commit.**

### Task 3: A store's readers, and what its log may let go of

**Files:**
- Modify: `graph-class.lisp` (slots), `graph.lisp` and
  `memory-graph.lisp` (`:log-keep-size`), `transactions.lisp`
  (`log-retire-floor`, `%open-log-in`, `close-store-log`),
  `transaction-streaming.lisp` (a session is a reader),
  `peer-streaming.lisp` (a pull is a reader; a device's floor),
  `transaction-log-streaming.lisp` (the older logs go),
  `package.lisp` (`*log-keep-size*`)
- Test: `tests/commit-feed-tests.lisp`, `tests/peer-feed-tests.lisp`,
  `tests/memory-log-tests.lisp`, `tests/commit-durability-tests.lisp`

**Interfaces:**
- Consumes: task 1's `open-commit-log`, `commit-log-retire`,
  `commit-log-retire-soon`, `commit-log-starts-above`.
- Produces:
  - Slots on `graph`: `log-readers` (a list), `log-readers-lock` (a
    recursive lock), `log-keep-size`: what `:log-keep-size` gave, or
    by default `(default-log-keep-size graph)`, a generic:
    `*log-keep-size*`, and `nil` for a `master-graph`.
  - `(call-as-log-reader graph position function)`: lists a reader
    whose position `position` gives (a function of no arguments =>
    an id), calls `function`, and takes the reader off the list
    however it ends. Before it lists: with the lock held, calls
    `(feed-starts-above graph)` and passes it to `function`, which
    decides (task 4). It asks for a retirement when it ends.
  - `(feed-starts-above graph)`: the id before the first of the older
    engine's replication logs when there is one, else
    `commit-log-starts-above`; 0 without a log.
  - `(log-retire-floor graph &key closing)` => `(values mark keep)`
    or `nil`, a generic with the readers' lock held by its caller:
    - a plain store, a slave: `(values mark 0)`, the mark as
      `log-retire-mark` gives it now (which it replaces);
    - a master, a hub: `(values (min mark readers...) keep-size)`;
    - a device: `(values (min mark push-ack) 0)`;
    - a memory graph: its image's position for the mark;
    - a store whose `tx/log-feeds` is there and whose role does not
      feed: `nil`.
  - `(retire-log graph &key closing)`: holds the readers' lock,
    takes the floor, deletes the older engine's replication logs
    that end at or below it (the oldest first, counted in the kept
    size), then `commit-log-retire`. What `%open-log-in`'s `:retire`
    closure, `close-store-log`, the open and a memory graph's
    checkpoint call.
  - `%open-log-in` gives `open-commit-log` the store's `replay-floor`
    as `:above`, `:keep nil`, and `(lambda () (retire-log graph))`'s
    floor as `:retire`; the open calls `retire-log` after its replay.
  - `stream-log-records` asks for a retirement when its place moves
    to another segment.
  - `make-graph`, `open-graph`, `make-memory-graph`,
    `open-memory-graph`: `:log-keep-size`, octets or `nil`, checked
    (`(or null (integer 0))`).

- [ ] **Step 1: Write the failing tests.**
  In `tests/commit-feed-tests.lisp` (segments small, `:log-keep-size 0`
  unless said):
  - `a-master-lets-go-of-what-its-slave-was-sent`: a session
    (`%fd-call-with-session`) that has taken records across three
    segments: one segment before the session's is left at most; the
    slave got every record.
  - `a-master-keeps-what-a-slow-slave-has-not-had`: a session that
    takes nothing while the master commits across four segments:
    none goes; when the session has taken all, they go.
  - `a-master-with-no-slave-keeps-its-size`: `:log-keep-size` of two
    segments' octets, commits across six: the last and two more are
    there; with `nil`, six.
  - `a-master-keeps-its-whole-log-unless-told`: no `:log-keep-size`,
    a session that has taken everything, commits across six
    segments, a close and an open: six. The same for a hub with
    `*log-keep-size*` bound to 0: one (`tests/peer-feed-tests.lisp`).
  - `a-master-opened-plain-keeps-its-feed` (exists): still passes,
    and add: opened as a master again, with a slave at 0, every
    record is sent.
  - `a-reader-taken-on-beside-a-retirement-has-its-records`: hold
    `retire-log` between its floor and its first delete (swap
    `commit-log-retire`), begin a session from 0 in another thread:
    it is not taken on until the retirement ends, and then it is
    refused or fed whole, never fed with a gap.
  - `an-older-store-s-replication-logs-go-by-the-floor`: `%fd-age`'s
    store, a session past the older logs' end, `:log-keep-size 0`:
    the `replication-*.log` files are gone, the oldest first; with a
    session inside them, they stay.
  - `a-master-s-close-and-open-retire-by-the-floor`.
  In `tests/peer-feed-tests.lisp`:
  - `a-hub-keeps-what-a-pull-is-reading`: a pull held before its
    answer (`%pf-pull`'s `before-answer`) with cursor 0 while the hub
    commits across segments: none goes; after it, they go.
  - `a-device-lets-go-of-what-its-hub-acknowledged`: a device's ops
    across four segments, a push acknowledged up to the third: the
    first two go; `%pf-unpushed` is the ops above the ack.
  - `a-device-that-has-not-pushed-keeps-its-log`.
  - `a-device-opened-plain-keeps-its-unpushed-ops` (exists): passes.
  In `tests/memory-log-tests.lisp`:
  - `a-memory-hub-s-checkpoint-lets-go-by-its-readers`: no pull:
    segments below the image and the size go; twin for a device
    (by its push-ack).
  - `a-memory-hub-s-checkpoint-keeps-what-a-pull-reads`.
  - `a-peer-s-checkpoint-keeps-its-segments` (unit 4): its
    expectation moves to "with `:log-keep-size nil`"; the default
    case is the two tests above.
  In `tests/commit-durability-tests.lisp`:
  - `a-keep-size-is-checked`: `:log-keep-size -1` and `:all` are
    refused by each of the four functions before anything is made.

- [ ] **Step 2: Run and see them fail**

Run: `tests/run-suite.sh commit-feed-suite`, `peer-feed-suite`,
`memory-log-suite`, `commit-durability-suite`.
Expected: the new tests fail; no other check does.

- [ ] **Step 3: Implement.** `feeds-from-log-p` stays as the test of
  the note; its three callers that mean "retire nothing" go through
  `log-retire-floor`. `log-retire-mark` goes.

- [ ] **Step 4: Run** the four suites, then `peer-compact-suite`,
  `peer-recovery-suite`, `applied-flag-suite`, `commit-steps-suite`.
  Expected: all pass.

- [ ] **Step 5: Mutants**: the readers left out of a master's floor
  (`a-master-keeps-what-a-slow-slave-has-not-had`); a device's
  push-ack left out (`a-device-that-has-not-pushed-keeps-its-log`);
  the lock not held across the deletes
  (`a-reader-taken-on-beside-a-retirement-has-its-records`); `nil`
  for a store that fed and is opened plain replaced by the mark
  (`a-master-opened-plain-keeps-its-feed`); the older logs deleted
  the newest first (`an-older-store-s-replication-logs-go-by-the-floor`).

- [ ] **Step 6: Commit.**

### Task 4: A reader that is behind

**Files:**
- Modify: `transaction-streaming.lisp` (`handshake-plist`,
  `check-handshake-plist`, `make-slave-session-handler`),
  `peer-streaming.lisp` (`make-peer-session-handler`,
  `peer-pull-phase`; `slave-behind-error` beside
  `invalid-handshake-data-error`), `package.lisp`
- Test: `tests/commit-feed-tests.lisp`, `tests/peer-feed-tests.lisp`,
  `tests/replication-runs.sh` and its Lisp files

**Interfaces:**
- Consumes: task 3's `call-as-log-reader`, `feed-starts-above`.
- Produces:
  - `slave-behind-error` (exported; readers `slave-behind-error-have`,
    `slave-behind-error-starts-above`): "this slave has transaction N
    and its master's log starts above M: it is to be made again from a
    copy of its master" (#10099 for how). Signalled by
    `check-handshake-plist` on a slave whose
    `load-highest-transaction-id` is below the handshake's
    `:log-starts-above`; `follow-master` lets it through as it does
    `invalid-handshake-data-error`, so `slave-loop`'s thread ends
    with it, and `replication-ended-by` has it (#10097).
  - A master's `handshake-plist` has `:log-starts-above`.
  - `make-slave-session-handler`: the session is a log reader; one
    whose id is below the start it is handed is logged ("slave at N,
    log starts above M") and closed, with nothing sent.
  - `make-peer-session-handler`: the pull is a log reader, with the
    device's cursor as its position; a cursor below the start makes
    the pull a full resync, logged at `info`. After such a pull
    `serve-pull` builds the manifest from the acknowledgement alone
    (new argument `whole-p`), where a pull the device asked to be
    full keeps the nodes it had: that device kept its cursor.
  - A session that gets `commit-log-segment-gone-error` logs it and
    ends.

- [ ] **Step 1: Write the failing tests.**
  - `a-slave-behind-the-log-s-start-is-sent-nothing`: a master with
    three segments retired, a session from 0: it ends with no record;
    the master's log says why.
  - `a-slave-at-the-log-s-start-is-fed`: a session from exactly
    `feed-starts-above`: every record above it arrives.
  - `a-slave-that-is-behind-stops-and-says-so`: `%fd-with-slave` with
    a stub master whose handshake has `:log-starts-above 5` and a
    slave at 0: its thread ended by `slave-behind-error`, with 0 and
    5; one connection was made, not two.
  - `a-slave-ignores-a-start-it-is-not-below`: the same with the
    slave at 5: it is fed.
  - `a-handshake-without-a-start-is-an-older-master-s`: no key: fed.
  - `a-slave-behind-an-older-store-s-logs-is-refused`: a store that
    was plain before it was a master under `*commits-to-files-p*`
    (its replication logs begin above 1), a session from 0: nothing
    sent. This is the gap #10080 names; before this task it is fed
    with one.
  - `a-device-behind-the-log-s-start-gets-its-scope`: a hub with a
    registered device whose manifest holds a node, segments retired
    past cursor 3, `%pf-pull hub 3`: the pull holds a create for
    every node in scope and no op of the log; the hub's log says so.
  - `a-create-put-off-in-a-whole-pull-is-sent-again`: the same
    pull acknowledged without one of its creates (a device that has
    an op to push for that node), and with the frontier as its new
    cursor: the hub's manifest lacks that node, and the next pull
    from that cursor holds its create again. A pull the device asked
    to be full, acknowledged with no create, leaves the manifest as
    it was.
  - `a-device-at-the-log-s-start-gets-ops`: cursor exactly at the
    start: the held node's edits come as ops, as
    `a-held-node-s-edits-come-from-the-log` has them.
  - In `tests/replication-runs.sh`'s pair for a master and a slave: a
    master given a keep size, a slave stopped, the master taken past
    the size, the slave started: it signals `slave-behind-error` and
    its store is as it was. For a hub and a device: the device left behind,
    then synced: it holds what the hub holds.
  - `an-id-is-drawn-above-a-mark-with-no-record`, for a store on disk
    and for a memory graph: a copy of the store with its log's last
    record cut off and its mark as it was (what a power loss can
    leave), opened: the next commit's id is above the mark. This one
    pins what `first-tx-id` does today and passes before the task:
    its mutant is what it is trusted by.

- [ ] **Step 2: Run and see them fail**: `commit-feed-suite`,
  `peer-feed-suite`; `tests/replication-runs.sh`.
- [ ] **Step 3: Implement.**
- [ ] **Step 4: Run** the same, and with `REPL_DEVICE_MEMORY=1` and
  `REPL_DEVICE_LAZY=1`. Expected: all pass.
- [ ] **Step 5: Mutants**: `<` for `<=` in the master's check
  (`a-slave-at-the-log-s-start-is-fed`); the check left out
  (`a-slave-behind-the-log-s-start-is-sent-nothing`); the slave
  retrying (`a-slave-that-is-behind-stops-and-says-so`); the hub's
  full resync left out
  (`a-device-behind-the-log-s-start-gets-its-scope`); the manifest
  kept through a whole pull
  (`a-create-put-off-in-a-whole-pull-is-sent-again`); `first-tx-id`
  without the mark (`an-id-is-drawn-above-a-mark-with-no-record`).
- [ ] **Step 6: Commit.**

### Task 5: The stamp on a memory graph's image

**Files:**
- Modify: `globals.lisp` (`+native-image-version+` 10,
  `+store-image-version+` 11), `memory-graph.lisp`
- Test: `tests/memory-graph-tests.lisp`, `tests/memory-log-tests.lisp`,
  `tests/multi-graph-tests.lisp` (its raw read of an image)

**Interfaces:**
- Produces:
  - `write-memory-image-native` writes version 10, version 9's layout;
    `restore-memory-image-native` reads 5 to 10.
  - `%write-memory-image-cl-store` writes the magic, 11 in four
    octets, then cl-store's octets; `%restore-node-image` reads past
    such a head, and reads a file without one as before.
  - Under `*commits-to-files-p*` both write what an engine before the
    log wrote (version 9; the bare list): the tests' older store.
  - `(image-stamped-p file)`: true for versions 10 and 11.
  - `make-memory-graph` writes an image before it returns.
  - `%open-memory-graph-1`, after its replay: an image that is not
    stamped, or none, is written (`%write-memory-checkpoint`).
- Consumes: nothing of tasks 1 to 4.

- [ ] **Step 1: Write the failing tests.**
  - `an-image-begins-as-an-older-engine-refuses` for a lazy and a
    plain memory graph: the file's first four octets are the magic,
    the next four hold 10 or 11.
  - `a-memory-graph-has-an-image-from-its-make`: made, killed
    (`%ml-crash`) with no close: the copy has a stamped image, and
    opens with the commits of its log.
  - `an-older-engine-s-image-is-stamped-at-its-first-open`: a store
    made and closed under `*commits-to-files-p*`, lazy and plain:
    not stamped; opened by this engine and crashed at once
    (`%ml-crash`): the copy's image is stamped and holds every node.
  - `an-image-of-version-nine-opens`, `a-bare-cl-store-image-opens`:
    the fixture above, read back whole.
  - `a-stamped-image-opens-again-and-is-not-written-twice`: an open of
    a stamped store writes no image (swap `write-memory-image`,
    declared `notinline`).
  - `an-image-of-a-later-version-is-refused`: the fourth to eighth
    octets set to 12: the open signals, and the file is as it was.
- [ ] **Step 2: Run**: `tests/run-suite.sh memory-graph-suite`,
  `memory-log-suite`. Expected: the new tests fail.
- [ ] **Step 3: Implement.**
- [ ] **Step 4: Run** `memory-graph-suite`, `memory-log-suite`,
  `multi-graph-suite`, `peer-compact-suite`, `peer-recovery-suite`.
  Expected: all pass.
- [ ] **Step 5: An older engine against it, by hand.** In the
  worktree `.worktrees/release-5.3` (5.3.1), in an image of its own:
  `open-memory-graph` on a lazy and a plain store that this branch
  made and killed, and `open-graph` on a store on disk of this
  branch. Expected: "Unsupported memory-image format v10" and "v11";
  "is storage format v4 but this build expects v3". Put the three
  messages in the handoff. Anything else: stop.
- [ ] **Step 6: Mutants**: version 9 written
  (`an-image-begins-as-an-older-engine-refuses`); the make's image
  left out (`a-memory-graph-has-an-image-from-its-make`); the first
  open's write left out
  (`an-older-engine-s-image-is-stamped-at-its-first-open`).
- [ ] **Step 7: Commit.**

### Task 6: Kills, the older store, the docs

**Files:**
- Modify: `tests/commit-kill.lisp`, `tests/commit-kill.sh`
  (`CK_RETIRE=1`: small segments and a keep size of 0, so a round
  retires), `tests/commit-steps-tests.lisp` (the steps of a
  retirement), `docs/commit-steps.md`, `docs/vivace-graph-v3-doc.org`
  (chapters 3, 5, 10 and 16, the API reference), `docs/architecture.md`
  and its figures if the disk table or the threads figure changes,
  `docs/tla/README.md` (the step table as built), `docs/windows.md`,
  `tests/README.md`, `CLAUDE.md`, `CHANGELOG.md`,
  `docs/perf-baselines.md`, the spec's header.

- [ ] **Step 1: The kill rounds.** `CK_RETIRE=1` for the roles
  `plain`, `master`, `hub`, `device`, `memory-hub`, `memory-device`
  at `:flushed`, and `CK_CHECKPOINT=1 CK_RETIRE=1` for the two memory
  roles. After each kill: the log opens, every read path against the
  model, and the log holds every record above its start. Expected:
  no round fails.
- [ ] **Step 2: A kill at each step of a retirement**
  (`commit-steps-suite`): between two deletes, and for the older
  logs between the last of them and the first segment: the store
  opens, and `feed-starts-above` is the id before what is left.
- [ ] **Step 3: The spec's test 6 as a whole**
  (`an-older-engine-s-store-comes-through`, `commit-feed-suite`): a
  store under `*commits-to-files-p*` with a `.txn` file left and a
  slave inside its replication logs: opened by this engine, the
  slave gets the leftover commit and the rest in order; when it has
  them and the keep size allows, the older logs go.
- [ ] **Step 4: Coverage** of the changed lines
  (`tests/coverage.sh`, `tests/coverage-report.py changed DIR
  experiment`): a test for each line it lists, or its reason.
- [ ] **Step 5: The docs**, each read against the code as built.
  CHANGELOG: Changed (a log that feeds retires; `:log-keep-size`;
  a slave behind is refused, a device behind is sent its scope; the
  image's version, which an engine before 6.0 refuses), with the
  upgrade note that a store's replication logs go.
- [ ] **Step 6: `tests/check-build-warnings.sh`**, the host-name
  check, and the Windows run of the suites touched. Expected: none,
  nothing, green.
- [ ] **Step 7: Commit.**

---

## What the review found (2026-12-30)

One fresh reviewer read the whole branch against this plan and the
spec's section 17, and ran three suites and five experiments of its
own.

**Two ways the first open of an older engine's store lost data**, both
fixed, each with a test seen to fail first:

1. An engine before the commit log wrote no `tx/log-feeds` note. A
   master's, a hub's or a device's store of such an engine, opened
   first in a role that does not feed (a script, or `migrate-graph`'s
   read of its source), had its `replication-*.log` files deleted by
   the open's retirement, and a device its unpushed ops with them. The
   tests' older store kept the note, so none saw it. Now its
   replication logs say that it has fed (`feeds-from-log-p`;
   `an-older-master-opened-plain-keeps-its-replication-logs`,
   `an-older-peer-opened-plain-keeps-its-feed`, on disk and in memory).
2. The first open of a memory device whose image is not stamped writes
   an image (task 5), and that checkpoint took up the marker of a pull
   that a kill had cut, before the device's start saw it: it was never
   told to sync whole again. An open's checkpoint leaves the marker
   (`an-older-device-s-pull-stays-pending-after-a-kill`).

**Also changed after it**: an open does not fail for a retirement that
cannot be looked at; the spec's test 6 as one test
(`an-older-engine-s-store-comes-through`); a checkpoint over a stamped
image beside older `.txn` files, killed before each step (task 5 had
dropped that state from the kill tests, with a wrong reason);
`no-pull-is-ahead-of-the-hub-s-disk` no longer races its writers.

**Left, and where it is recorded**: a log that an `experiment` build
since #10077 made over a store with a mark starts, by its number, at 0
(the CHANGELOG's upgrade note; #10110); the review's small points
(#10110); an older master's leftover `.txn` file that a plain open
applies and logs nowhere, which predates this unit (#10109).

**Decided by the session against a gate of this plan, for Kevin to
confirm**: task 2 went on with 256 MiB though records of 1,000 octets
gained 2.6 times, under the factor of three (small records gained 7.3
times, and an open of 256 MiB is 1.8 s where it was 11.5 s); the
Windows run is not done, since the branch is not on the forge.
