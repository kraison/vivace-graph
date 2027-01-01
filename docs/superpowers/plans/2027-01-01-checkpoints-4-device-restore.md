# A Device's Restore: Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** A device's store, on disk or in memory, is put back from its
checkpoint by an open after a power loss, as the other roles' are
since unit 3; its own ops above the checkpoint are replayed, and its
next sync is a full one that brings back what it had pulled (#10121,
unit 4 of the checkpoint design, #10082; tracker #10085).

**Architecture:** Three small changes. (1) The replay of a device's
log reconciles a write with what the store holds: an update of a node
that is not there becomes a create, a delete of one is dropped
(`reconcile-absent-writes`, beside the filtered slave's
`reconcile-slave-writes` in `transactions.lisp`). (2)
`restore-at-open` restores a device's store when its opener says it
is a device. (3) An open that finds a device's store restored puts
down the two marks that exist already: `pull-pending.dat`, so that
`repair-cut-pull` builds the views and indexes again from the nodes,
and `resync-needed.dat`, so that the next `peer-sync` is a full
resync that purges what the hub does not ship.

**Tech Stack:** Common Lisp (SBCL first; `#+ccl`, `#+ecl` arms kept),
FiveAM, unit 3's restore (`restore-at-open`, `%gos-restored`,
`%read-restored-note`, `*restore-cut*`, `with-rst-power-loss`), the
device tests' helpers (`pv-open`, `pv-ship`, `pv-edit`,
`pcd-memory-device`, `pcd-op-count`, `%ml-crash`, `%ml-titles`), the
real pairs of `tests/replication-runs.sh`.

**Spec:** `docs/superpowers/specs/2026-12-31-checkpoints-design.md`,
section 10 and section 16, point 16. The facts are in
`docs/superpowers/notes/2026-12-31-checkpoints-audits.md`, Part 3 (its
line numbers are old: find each function by name), and in the
comments on #10121 of 2027-01-01: the probe that was run, and Kevin's
decision for the first way ("Option 1").

## Global Constraints

- Lisp: spaces only, 80 columns, terse comments that point to the
  spec or the issue.
- No host names in any file, commit message or issue text.
- Never weaken a test. Each new test is seen to fail with its fix
  removed before it is trusted. Three of unit 3's tests state what
  this unit changes, and are changed with it; task 2 and task 3 name
  them.
- Run the suites a task names with `tests/run-suite.sh SUITE`, one at
  a time; a run over ten minutes in `systemd-run --user`. Never the
  whole main suite by hand.
- `linear-hash.lisp` is not touched: the signal the probe met
  (`nonexistent-key-error`) is right, and the replay stops asking for
  it.
- A special variable that `transactions.lisp` binds is `defvar`ed in
  `globals.lisp`.
- The peer wire is not touched: no packet, tag or handshake changes.
- Windows, ECL, CCL and macOS are not run in this unit.
- One commit per task, with the session's attribution lines. The
  CHANGELOG entry is written in the task that changes behaviour, the
  manual in the last task.
- Nothing is merged or pushed without Kevin's word. This branch sits
  on unit 3's (`checkpoints-3-10120`), which is not merged yet.

## What this unit decides (mine, for Kevin to see)

1. **The rule holds at every replay of a device's log, not only after
   a restore.** On disk a replay that is no restore never meets a
   node that is gone, so nothing changes there. In memory it does,
   after every kill that loses a pull: today the device's edited
   node is found by id and is in no scan by type, and a deleted one
   is found as a tombstone; with the rule the edited node is in the
   scans and the deleted one is not there. One rule for both is less
   code and one behaviour to document. Cost if wrong: a memory
   device's state between a kill and its full sync differs from
   today's.
2. **A hub's replay, a slave's and a plain store's do not reconcile.**
   Nothing takes a node out of their files without a record; for
   them a record of a node that is gone is damage, and the open
   fails on it as now.
3. **The marks are put down by the open, each time it finds the store
   restored** (by this open's restore or by the note of an earlier
   open that failed), before the replay; not by a step of the
   restore. A kill between the restore and the marks is then covered
   by the note.
4. **A device's files opened in another role are still not restored**
   (unit 3's `%device-store-p`): such an open has no full sync to
   mend what the restore takes away.
5. **A pull stays a change that does not count** (the design's kind
   1): the other side holds it, and the full sync brings it again.
6. **An edge whose end a lost pull brought is replayed as it is**, a
   dangling edge until the sync ships the end. The engine's builds
   expect one; an application's view function on a device must too,
   as it must in memory today. The manual says so.
7. **No change to the TLA+ model or the model-based test**: neither
   has a peer. The real pair (task 4) is this unit's end-to-end
   check.
8. **Not fixed here, with an issue of its own:** a node that a lost
   pull brought and the device then edited takes the device's own
   origin when the replay makes it, where the hub shipped it with
   another. It matters for a unique slot scoped by `:origin` only,
   until the hub purges the node or the device is compacted. A
   memory device has this today.

## Review Focus

1. **A node that was there at the checkpoint, changed by a lost pull,
   then edited by the device.** The replay's update takes out the
   index entries of the value the record knew, not of the value the
   restored files hold. Expected: after the open no unique claim,
   view or index entry of the checkpoint's value is left. Test in
   task 2 (`a-restored-device-s-indexes-are-built-again`).
2. **The device's push after a restore.** Its push-ack goes back to
   the checkpoint's, and the log may begin above it. Expected: the
   push reads from where the log begins and signals nothing. Test in
   task 2 (`a-restored-device-pushes-from-where-its-log-begins`).
3. **A clean close between the restore and the first sync.** A clean
   close takes `pull-pending.dat` up. Expected: `resync-needed.dat`
   stays until a sync ends with nothing deferred. Test in task 2
   (`a-restored-device-stays-marked-across-a-clean-close`).
4. **Two writes of one node that is gone, in one transaction.**
   Expected: the first update becomes the create and a later one
   stays an update. Test in task 1 on `reconcile-absent-writes`
   itself, with a hand-made list.
5. **A view over an edge whose end is gone.** Expected: the open
   rebuilds the view and a map function that stands a missing end
   sees the edge. Test in task 2
   (`a-view-over-an-edge-whose-end-is-gone-is-built`).

## Files

- Modify: `globals.lisp` (`*reconcile-absent-writes*`),
  `transactions.lisp` (`reconcile-absent-writes`, its call in
  `apply-transaction`, its binding in `%replay-record` and
  `%recover-transaction-file`; `%mark-device-restored`; the docstring
  of `peer-resync-needed-file`), `store-restore.lisp`
  (`restore-at-open`), `graph.lisp` and `memory-graph.lisp` (the
  marks at an open that finds the store restored).
- Test: `tests/peer-vector-tests.lisp`, `tests/memory-log-tests.lisp`
  (task 1), `tests/store-restore-tests.lisp` (tasks 2 and 3),
  `tests/peer-replication/device.lisp` and, if its checks need it,
  `tests/peer-replication/hub.lisp` (task 4).
- Docs: `CHANGELOG.md`, `docs/vivace-graph-v3-doc.org` ("The restore
  at an open", and the peer chapter's lost pull), `CLAUDE.md` (the
  `.dirty` paragraph says a device is not restored),
  `docs/superpowers/specs/2026-12-31-checkpoints-design.md` (section
  10's "least settled" paragraph becomes what was decided).
  `docs/architecture.md`: no figure shows a role's restore; say
  "figures unchanged" unless task 5's reading finds one that does.

---

### Task 1: A device's replay reconciles

**Files:**
- Modify: `globals.lisp`, `transactions.lisp`
- Test: `tests/peer-vector-tests.lisp` (`peer-vector-suite`),
  `tests/memory-log-tests.lisp` (`memory-log-suite`)

**Interfaces:**
- Produces: `*reconcile-absent-writes*` (special, default `nil`);
  `(reconcile-absent-writes writes graph) => writes`, a fresh list in
  the same order.

- [ ] **Step 1: Write the failing tests, on disk.** In
  `tests/peer-vector-tests.lisp`, a helper and three tests. The helper
  is the probe's, whose code is in the comment on #10121:

```lisp
(defun %pv-replay-after-lost-pull (kind check)
  "Ship a node to a device on disk, make the device's own op of KIND
on it (:update, :delete or :edge), take the node out of the files with
no record, and open the store so that the op is replayed.  CHECK is
called with the open graph and the node's id."
  ...)
```

  It ships with `(pv-ship g pulled (pv-data "pulled" 0.5 0.5))`,
  takes the node out with `(graph-db::apply-peer-purge g (list
  pulled))`, closes with `:snapshot-p nil`, calls
  `(leave-last-commit-to-replay g)`, and opens with `(pv-open
  #'open-graph dir)`. Unlike the probe it has no `handler-case`: a
  signal fails the test.

  - `a-device-s-replayed-update-of-a-node-that-is-gone-makes-it`:
    `(slot-value (lookup-vertex pulled) 'title)` is `"edited"`; the
    titles by a scan of `pv-doc` are `("edited")`; `(pv-hits g (pv-vec
    0.5 0.5))` holds `pulled`; `(pcd-op-count g)` is 1.
  - `a-device-s-replayed-delete-of-a-node-that-is-gone-is-dropped`:
    `(lookup-vertex pulled)` is `nil`; the scan is empty;
    `(pcd-op-count g)` is 1.
  - `a-device-s-replayed-edge-to-a-node-that-is-gone-opens`: the edge
    is found by `lookup-edge`; `(lookup-vertex pulled)` is `nil`.

- [ ] **Step 2: Run them.** `tests/run-suite.sh peer-vector-suite`.
  Expected: the first two fail with `NONEXISTENT-KEY-ERROR`, the
  third passes (the probe's result).

- [ ] **Step 3: The rule.** In `globals.lisp`:

```lisp
(defvar *reconcile-absent-writes* nil
  "True while a device's log is replayed: a write of a node that is
not in the store is reconciled (RECONCILE-ABSENT-WRITES, GH #10121).")
```

  In `transactions.lisp`, after `reconcile-slave-writes`:
  `(reconcile-absent-writes writes graph)`. For each write in order:
  a `tx-delete` (matched first: it is a `tx-update`) of a node that
  is not there is left out; a `tx-update` of one becomes
  `(make-instance 'tx-create :node (node write))`, and the id is
  remembered so that a later write of the same node in this list is
  kept as it is; everything else is kept. "Not there" is
  `(null (%slave-current-node (node write) graph))`: a node that is
  there as deleted is there.

  In `apply-transaction`, beside the slave's branch and before
  `prepare-count-pass`:

```lisp
(when (and *reconcile-absent-writes* (null plan))
  (setq writes (reconcile-absent-writes writes graph)))
```

  In `%replay-record` and in `%recover-transaction-file`, bind
  `*reconcile-absent-writes*` to `(and (peer-graph-p graph) (eq
  (peer-role graph) :device))` around the apply.

- [ ] **Step 4: Run them.** `tests/run-suite.sh peer-vector-suite`.
  Expected: all pass.

- [ ] **Step 5: The rule itself, and who does not have it.** Tests:
  - `reconcile-absent-writes-makes-one-create` (Review Focus 4), in
    `tests/peer-vector-tests.lisp`: on a device, a hand-made list of
    two `tx-update`s (`pv-update`) of one id that is not in the
    store, then a `tx-delete` of another absent id. The result has
    two writes: a `tx-create` whose class is exactly `tx-create`,
    then the second `tx-update` itself (`eq`).
  - `a-hub-s-replay-does-not-make-up-a-node`: the helper's steps on a
    hub's store (`with-rst-hub`'s keys, or `%pf-make root :hub`),
    the node taken out by `graph-db::peer-purge-node` under
    `graph-db::with-pulled-writes`; the open signals
    `graph-db::nonexistent-key-error`. Seen to fail when the binding
    in `%replay-record` is `t` for every graph.

- [ ] **Step 6: The memory twins.** In `tests/memory-log-tests.lisp`:
  - `a-memory-device-s-edit-of-a-lost-pull-s-node-is-in-its-scans`:
    `a-pull-stays-pending-after-a-kill` with the own create replaced
    by an update of the pulled node's title to `"edited"`. After the
    open of the copy: `(%ml-titles g)` is `("edited")`;
    `(pcd-op-count g)` is 1; `resync-needed.dat` is there. Red before
    step 3 (the scan was empty: the probe).
  - `a-memory-device-s-delete-of-a-lost-pull-s-node-leaves-nothing`:
    the same with a delete; `(lookup-vertex pulled)` is `nil`. Red
    before step 3 (a tombstone was found).
  - `an-older-memory-device-s-edit-of-a-lost-pull-s-node-is-made`:
    the same update in `an-older-device-s-pull-stays-pending-after-
    a-kill`'s store, which replays `.txn` files
    (`%recover-transaction-file`). Seen to fail with that function's
    binding removed.

- [ ] **Step 7: Run.** `tests/run-suite.sh memory-log-suite`, then
  `peer-vector-suite`, `peer-feed-suite`, `peer-recovery-suite`,
  `peer-cut-pull-suite` (find the suite's name in
  `tests/peer-cut-pull-tests.lisp`), `commit-feed-suite`. Expected:
  all pass; a test that stated the tombstone or the empty scan is
  changed by a ruling in the ledger, with its old case kept where it
  still exists.

- [ ] **Step 8: CHANGELOG** (Changed: a device's replay), **commit.**

### Task 2: The restore of a device's store on disk

**Files:**
- Modify: `store-restore.lisp`, `transactions.lisp`, `graph.lisp`
- Test: `tests/store-restore-tests.lisp` (`store-restore-suite`)

**Interfaces:**
- Consumes: task 1's rule; unit 3's `restore-at-open`,
  `%gos-restored`, `%read-restored-note`.
- Produces: `(%mark-device-restored location)`: makes
  `pull-pending.dat` and `resync-needed.dat` in the store's
  directory, each flushed, and the directory flushed
  (`%flush-written` or the helper `store-flush.lisp` has for a new
  file). Idempotent.

- [ ] **Step 1: The test store.** In `tests/store-restore-tests.lisp`:
  `with-rst-device ((g root) &body body)`: as `with-rst-store`, in
  the boot `"boot-a"` with `*rst-left*` bound, but the store is
  `(pv-open #'make-graph root)`; and `(%rst-open-device copy)`: the
  keys of `pv-open` with `:if-not-closed :recover` through
  `open-graph`. Grep the suite's directory for both names first.

- [ ] **Step 2: Write the failing test.**
  `a-device-is-restored-and-keeps-its-own-ops`:
  1. `(pv-ship g a (pv-data "a" 1 0))`; `(checkpoint-graph g)`.
  2. Lost pulls: `(pv-ship g b (pv-data "b" 0 1))`; `(pv-edit g a
     (pv-data "a" 1 0) (pv-data "a2" 1 0))`.
  3. Own ops: a `pv-doc` "mine"; an update of `b`'s title to
     `"b-mine"`.
  4. `with-rst-power-loss` with a damage that zeroes a range of
     `heap.dat` (`%rst-zero`), then `(%rst-open-device copy)`,
     warnings collected as unit 3's tests do.

  Expected after the open: one `store-restored-warning`
  (`%rst-restored`); the titles by a scan are `("a" "b-mine"
  "mine")`; `(pcd-op-count g2)` is 2; `resync-needed.dat` and
  `pull-pending.dat` are in the copy; `(graph-db::pull-pending-p
  g2)` is true. Then the sync's stand-in: `(pv-ship g2 a (pv-data
  "a2" 1 0))`, and the titles are `("a2" "b-mine" "mine")`.

- [ ] **Step 3: Run it.** `tests/run-suite.sh store-restore-suite`.
  Expected: fails at the warning (no restore) and at the titles.

- [ ] **Step 4: The restore and the marks.**
  - `restore-at-open`: the two lines `(not device-p)` and `(not
    (%device-store-p location))` become `(or device-p (not
    (%device-store-p location)))`. The docstring and
    `%device-store-p`'s say what is so now: a device's files are
    restored for an opener that is a device, and for no other.
  - `transactions.lisp`: `%mark-device-restored`, beside
    `note-peer-pull-pending`. `peer-resync-needed-file`'s docstring:
    also a device on disk that was restored.
  - `graph.lisp`, in `%open-graph-1`, right after the `id` of the
    restore or of the note is known: `(when (and id (eq peer-role
    :device)) (%mark-device-restored location))`.

- [ ] **Step 5: Run it.** Expected: passes. Unit 3's
  `a-device-is-not-restored-yet` now fails: it becomes
  `a-device-without-a-checkpoint-opens-as-before` (the same store
  with no `checkpoint-graph`: a `files-not-trusted-warning`, no
  `store-restored-warning`, no `resync-needed.dat`).
  `a-devices-store-is-not-restored-in-another-role` must still pass
  unchanged.

- [ ] **Step 6: The marks survive a kill.**
  `a-restored-device-is-marked-by-the-open-after-a-kill`: the open
  of the copy is cut by `*restore-cut*` after the restore's last
  step (a `throw`, as `restore-cut-at-each-step` does), so that the
  restore is whole and no mark is down; assert that
  `resync-needed.dat` is not there. The second open of the copy
  finds both marks down and gives the `store-restored-warning`. Seen
  to fail when step 4's `when` looks at `restore-at-open`'s value
  alone. Its twin cut at step 2 (`:restoring`): the second open
  restores again and marks.

- [ ] **Step 7: The Review Focus tests.**
  - `a-restored-device-s-indexes-are-built-again` (1): in the schema
    of `tests/peer-unique-tests.lisp` (`*pu-graph-name*`, a class
    with a `:unique` slot; its own helpers ship and edit as the hub,
    `pu-authored-create` among them): a node with the unique value
    `"v1"` at the checkpoint; the hub's edit to `"v2"`, lost; the
    device's own edit to `"v3"`; power loss; open. Then a new node
    of the device with the value `"v1"` commits, and one with `"v3"`
    is refused as a duplicate.
  - `a-restored-device-pushes-from-where-its-log-begins` (2): a
    device opened with `:log-keep-size 0` and a small
    `graph-db::*log-segment-size*` (`%tl-with`), so that each own op
    closes a segment. In order: own ops 1 to 3, none acked;
    `(checkpoint-graph g)`, whose copy holds the push-ack of before
    any ack; the push-ack set to the third op's id by the engine's
    own function for an ack (find it by `push-ack` in
    `transactions.lisp`); own op 4; `(graph-db::retire-log g)`, and
    an assertion that the log now begins above op 3 (the floor is
    the lower of the checkpoint's id and the ack). Power loss; open:
    the restored push-ack is below where the log begins.
    `(pcd-op-count g2)` returns 1 without a signal.
  - `a-restored-device-stays-marked-across-a-clean-close` (3): after
    step 2's open, `(close-graph g2)` and a plain
    `(pv-open #'open-graph copy)`: `resync-needed.dat` is there.
  - `a-view-over-an-edge-whose-end-is-gone-is-built` (5): in a
    schema of the test's own with a view over an edge class whose
    map function yields the title of the edge's `to` vertex or
    `"gone"` when there is none: the device ships in a vertex after
    the checkpoint, makes its own edge to it, power loss, open. The
    view holds one row, `"gone"`.

- [ ] **Step 8: Run.** `tests/run-suite.sh store-restore-suite`, then
  `checkpoint-suite`, `peer-vector-suite`, `peer-unique-suite` (its
  name as the file gives it), `peer-compact-suite`. Expected: all
  pass.

- [ ] **Step 9: CHANGELOG** (Added: a device's store is restored),
  **commit.**

### Task 3: A memory device

**Files:**
- Modify: `memory-graph.lisp`
- Test: `tests/store-restore-tests.lisp`

**Interfaces:**
- Consumes: `%mark-device-restored`; task 2's `restore-at-open`.

- [ ] **Step 1: Write the failing test.**
  `a-memory-device-s-files-beside-its-image-are-restored`, which
  takes the place of unit 3's `a-memory-device-is-not-restored-yet`:
  a memory device (`pcd-memory-device #'graph-db::make-memory-graph`)
  in the boot `"boot-a"`; `(pv-ship g a ...)`;
  `(graph-db::checkpoint-memory-graph g)`; an own update of `a`; a
  lost pull `(pv-ship g b ...)`; the copy (`with-rst-copy`), in which
  one file that the checkpoint holds beside the image (the first of
  `%ck-names` that is no directory) is zeroed; the open in the boot
  `"boot-b"`.

  Expected: a `store-restored-warning`; the zeroed file's octets are
  the checkpoint's; `a` has the own edit; `b` is not there;
  `resync-needed.dat` is there; `(pcd-op-count g2)` is 1.

- [ ] **Step 2: Run it.** Expected: fails at the warning.

- [ ] **Step 3: The marks.** In `open-memory-graph`, right after
  `restored` is known: `(when (and restored (eq peer-role :device))
  (%mark-device-restored location))`. (Task 2's change of
  `restore-at-open` is what lets the restore through.)

- [ ] **Step 4: Run.** `tests/run-suite.sh store-restore-suite`,
  `memory-log-suite`, `memory-graph-suite`, `peer-cut-pull-suite`.
  Expected: all pass. The twin of task 2's kill test for memory
  (`a-restored-memory-device-is-marked-by-the-open-after-a-kill`)
  is added here and seen to fail without step 3.

- [ ] **Step 5: CHANGELOG, commit.**

### Task 4: The real pair

**Files:**
- Test: `tests/peer-replication/device.lisp`; `hub.lisp` of the same
  directory only if one of its checks counts what this adds.

- [ ] **Step 1: The phase.** In the device's script, for the device
  on disk (no `REPL_DEVICE_MEMORY`), beside the "LOST PULL" block:
  1. Right after `make-graph`, before the first pull:
     `(checkpoint-graph g)`. Everything the device pulls is then a
     lost pull for a restore.
  2. After the last phase and before the close: an own edit of the
     inspection, of a slot that the hub's script does not check
     (read `hub.lisp`'s checks first); then a copy of the store's
     directory as it is (`graph-db::%copy-directory-tree`), and the
     close.
  3. The copy is opened as in another boot of the machine, with
     `:if-not-closed :recover` and the device's keys. The boot's
     identity is swapped as the suites' `with-cj-boot` swaps it
     (read its definition; the script has no FiveAM, so it does the
     swap itself around this one open).
  4. Checks: a `store-restored-warning` was signalled; before the
     sync the inspection is there with the own edit (the replay made
     it) and the depot is not; after `(peer-sync g2)` the depot and
     the inspection are there, Item-1 is not, the inspection has the
     own edit and what the hub's phase 3 gave it, and
     `resync-needed.dat` is gone.

- [ ] **Step 2: Run.** `tests/replication-runs.sh here`. Expected:
  four lines `ok RUN (N checks)`, the peer run's count higher by
  this phase's checks. Before task 1's rule the third step's open
  fails: seen once by running this phase on a tree with task 1's
  binding removed.

- [ ] **Step 3: Commit.**

### Task 5: The manual, coverage, the handoff

- [ ] **Step 1: Docs.** The manual's "The restore at an open": a
  device is restored; what its replay does with a node that is gone;
  the full sync that follows; the dangling edge and what a view
  function must stand; the origin limit (decision 8). The peer
  chapter's lost pull: the edited node is in the scans (decision 1).
  `CLAUDE.md`'s `.dirty` paragraph. The design's section 10.
  `docs/architecture.md`: read the figures' text for "device" and
  "restore"; re-date the page if one changes, else say so.
- [ ] **Step 2: File the issue** for decision 8 (search first), under
  the tracker #10085 and on board 6.
- [ ] **Step 3: Coverage.** `tests/coverage.sh` with `COVER_SUITES`
  of the suites this plan names, then `tests/coverage-report.py
  changed DIR checkpoints-3-10120`. Each line it lists gets a test
  or a reason.
- [ ] **Step 4: Mutations.** Each of: the `tx-delete` arm, the
  `tx-update` arm, the remembered id, the `(null plan)` test, each
  of the two bindings, the `or device-p` in `restore-at-open`, each
  of the two marks, each of the two opens' `when`. Every one is
  caught by a test, or gets one.
- [ ] **Step 5:** `tests/check-build-warnings.sh`; `posix-suite`
  (unit 2's lesson); the host-name grep.
- [ ] **Step 6: The whole-branch review**, one fresh reviewer, on
  `git diff checkpoints-3-10120...HEAD`; one fix pass.
- [ ] **Step 7: The "Built" section** of this plan, the handoff on
  #10121 (`Ready for review:`), `Where this stands:` on #10085.
