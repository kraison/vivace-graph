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
resync that purges what the hub does not ship. The second mark is
new to a device on disk, so what moves a store's files (a
compaction, a migration) learns to carry it.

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
comments on #10121: the probe that was run, Kevin's decision for the
first way ("Option 1", 2027-01-01), the callers' audit, and the
builder's check of this plan (2027-01-02), whose twelve findings this
text has taken in.

## Global Constraints

- Lisp: spaces only, 80 columns, terse comments that point to the
  spec or the issue.
- No host names in any file, commit message or issue text.
- Never weaken a test. Each new test is seen to fail with its fix
  removed before it is trusted. Two of unit 3's tests state what this
  unit changes (`a-device-is-not-restored-yet`,
  `a-memory-device-is-not-restored-yet`) and are changed with it in
  task 2; `a-devices-store-is-not-restored-in-another-role` passes
  unchanged.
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
   mend what the restore takes away. One case cannot be held to
   this: a restore that was cut has already deleted the store's
   files, and whoever opens it next must finish it. That open puts
   the marks down when the restored files are a device's, whatever
   its own role, so that the device's next open finds them.
5. **A pull stays a change that does not count** (the design's kind
   1): the other side holds it, and the full sync brings it again.
6. **An edge whose end a lost pull brought is replayed as it is**, a
   dangling edge until the sync ships the end. The engine's builds
   expect one; an application's view function on a device must too,
   as it must in memory today. The manual says so.
7. **A deleted node can be seen again for a moment during the full
   sync.** The dropped delete leaves no tombstone, so the sync's
   first session applies the hub's copy of the node; the push then
   carries the delete, and the next session of the same `peer-sync`
   takes the node away. Today's tombstone in memory holds the hub's
   copy back. Cost if wrong: a reader on the device sees the node
   between two sessions of one sync.
8. **No change to the TLA+ model or the model-based test**: neither
   has a peer. The real pair (task 4) is this unit's end-to-end
   check. It shows the restore, the replay, the full sync's purge,
   the push and the merge; it does not show a node that the replay
   made (no phase of that run ships a new node after the first), for
   which the suites' stand-in is the check.
9. **Not fixed here, with an issue of its own:** a node that a lost
   pull brought and the device then edited takes the device's own
   origin when the replay makes it, where the hub shipped it with
   another. It matters for a unique slot scoped by `:origin` only,
   until the hub purges the node or the device is compacted. A
   memory device has this today.
10. **A machine with no boot identity** reads every marker as a power
    loss (unit 1's rule). A device there is restored, and synced in
    full, after every kill once it has a checkpoint; every memory
    device has one from its make. Linux and macOS have an identity.

## Review Focus

1. **A node that was there at the checkpoint, changed by a lost pull,
   then edited by the device.** The replay's update takes out the
   index entries of the value the record knew, not of the value the
   restored files hold. Expected: after the open no unique claim of
   the checkpoint's value is left. Test in task 2
   (`a-restored-device-s-indexes-are-built-again`).
2. **The device's push after a restore.** Its push-ack goes back to
   the checkpoint's, and the log may begin above it. Expected: the
   push reads from where the log begins and signals nothing. Test in
   task 2 (`a-restored-device-pushes-from-where-its-log-begins`).
3. **A compaction between the restore and the first sync.** It writes
   the store's files anew. Expected: `resync-needed.dat` is in the
   compacted store, on disk and in memory. Tests in task 3.
4. **A node made and deleted in one transaction.** Its create and its
   delete are both in the record, and the node is not in the store
   when the list is read. Expected: the delete is kept, and the
   replay leaves a tombstone as today. Tests in task 1.
5. **A view over an edge whose end is gone.** Expected: the open
   rebuilds the view, and a map function that stands a missing end
   sees the edge. Test in task 2
   (`a-view-over-an-edge-whose-end-is-gone-is-built`).

## Files

- Modify: `globals.lisp` (`*reconcile-absent-writes*`),
  `transactions.lisp` (`reconcile-absent-writes`, its call in
  `apply-transaction`, its binding in `%replay-record` and
  `%recover-transaction-file`; `%mark-device-restored`; the docstring
  of `peer-resync-needed-file`), `store-restore.lisp`
  (`restore-at-open`, `%device-store-p`), `graph.lisp` and
  `memory-graph.lisp` (the marks at an open that finds the store
  restored), `backup.lisp` (`+peer-sidecar-files+`), and, only if
  task 3's memory test says so, the memory arm of `compact-device`
  in `peer-streaming.lisp`.
- Test: `tests/peer-vector-tests.lisp`, `tests/memory-log-tests.lisp`
  (task 1), `tests/store-restore-tests.lisp` (tasks 1 to 3),
  `tests/peer-compact-tests.lisp` (task 3),
  `tests/peer-replication/schema.lisp`, `device.lisp` and `hub.lisp`
  (task 4).
- Docs: `CHANGELOG.md` (with its line that says a device is not
  restored), `docs/vivace-graph-v3-doc.org` ("The restore at an
  open", and the peer chapter's lost pull), `CLAUDE.md` (the `.dirty`
  paragraph), the design's section 10, and the comments that say
  "in-memory" of what is now both: `repair-cut-pull`'s docstring,
  `peer-sync`'s comment, the comment above `%checkpoint-side-files`'
  call in `memory-graph.lisp`. `docs/architecture.md`: no figure
  shows a role's restore; say "figures unchanged" unless task 5's
  reading finds one that does.

---

### Task 1: A device's replay reconciles

**Files:**
- Modify: `globals.lisp`, `transactions.lisp`
- Test: `tests/peer-vector-tests.lisp` (`peer-vector-suite`),
  `tests/memory-log-tests.lisp` (`memory-log-suite`),
  `tests/store-restore-tests.lisp` (the hub's test)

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
  `(reconcile-absent-writes writes graph)`. It reads the list in
  order and keeps a table of the ids that an earlier write of the
  list makes: every `tx-create` it keeps, and every update it turns
  into one. A node is "there" when
  `(%slave-current-node (node write) graph)` finds it (a node that is
  there as deleted is there) or its id is in the table. Then: a
  `tx-delete` (matched first: it is a `tx-update`) of a node that is
  not there is left out; a `tx-update` of one becomes
  `(make-instance 'tx-create :node (node write))`; everything else
  is kept. Do not copy `reconcile-slave-write`'s shape: it looks at
  the store alone, and so brings back a node that one transaction
  made and deleted (a `create` and a `delete` of one id are both in
  `writes`, the creates first).

  In `apply-transaction`, beside the slave's branch and before
  `prepare-count-pass`:

```lisp
(when *reconcile-absent-writes*
  (setq writes (reconcile-absent-writes writes graph)))
```

  In `%replay-record` and in `%recover-transaction-file`, bind
  `*reconcile-absent-writes*` to `(and (peer-graph-p graph) (eq
  (peer-role graph) :device))` around the apply. Both backends go
  through these two: a memory device has no replay of its own.

- [ ] **Step 4: Run them.** `tests/run-suite.sh peer-vector-suite`.
  Expected: all pass.

- [ ] **Step 5: A node made and deleted in one transaction, and who
  does not have the rule.** Tests:
  - `reconcile-absent-writes-keeps-a-delete-of-a-node-the-list-makes`
    (Review Focus 4), in `tests/peer-vector-tests.lisp`: on a
    device, a hand-made list for ids that are not in the store: a
    `tx-create` of X, a `tx-delete` of X, a `tx-update` of Y
    (`pv-update`), a `tx-delete` of Z. The result has three writes:
    the create and the delete of X themselves (`eq`), then a write
    of Y whose class is exactly `tx-create`.
  - `a-device-s-replay-of-a-node-made-and-deleted-leaves-a-tombstone`:
    on a device on disk, one transaction makes a `pv-doc` and calls
    `mark-deleted` on it; close, `leave-last-commit-to-replay`,
    open. `(lookup-vertex id)` is a deleted node, as before this
    unit. Seen to fail when the table holds converted updates only.
  - `a-hub-s-replay-does-not-make-up-a-node`, in
    `tests/store-restore-tests.lisp` (its hub helpers load after
    `peer-vector-tests`): on a hub's store (`%rst-hub-keys`), a node
    is updated, then taken out of the files by
    `graph-db::peer-purge-node` inside `graph-db::with-pull-lock`;
    close, `leave-last-commit-to-replay`, open: the open signals
    `graph-db::nonexistent-key-error`. Seen to fail when the binding
    in `%replay-record` is `t` for every graph. If the purge does
    not run on a hub, the node is taken out on a device's store that
    is then opened as a plain store's replay would read it: find the
    smallest such stand-in and say which in the ledger.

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
  `peer-vector-suite`, `store-restore-suite`, `peer-feed-suite`,
  `peer-recovery-suite`, the suite of
  `tests/peer-cut-pull-tests.lisp`, `commit-feed-suite`. Expected:
  all pass; a test that stated the tombstone or the empty scan is
  changed by a ruling in the ledger, with its old case kept where it
  still exists.

- [ ] **Step 8: CHANGELOG** (Changed: a device's replay), **commit.**

### Task 2: The restore of a device's store, on disk and in memory

One commit: the change of `restore-at-open` lets a memory device's
restore through as well as a disk device's, since both opens already
say `:device-p`.

**Files:**
- Modify: `store-restore.lisp`, `transactions.lisp`, `graph.lisp`,
  `memory-graph.lisp`
- Test: `tests/store-restore-tests.lisp` (`store-restore-suite`)

**Interfaces:**
- Consumes: task 1's rule; unit 3's `restore-at-open`,
  `%gos-restored`, `%read-restored-note`.
- Produces: `(%mark-device-restored location)`: makes
  `pull-pending.dat` and `resync-needed.dat` in the store's
  directory, each flushed, and the directory flushed (the helper
  `store-flush.lisp` has for a new file). Idempotent.

- [ ] **Step 1: The test stores.** In `tests/store-restore-tests.lisp`:
  `with-rst-device ((g root) &body body)`: as `with-rst-store`, in
  the boot `"boot-a"` with `*rst-left*` bound, but the store is
  `(pv-open #'make-graph root)`; and `(%rst-open-device copy)`: a
  call of `open-graph` of its own with `pv-open`'s keys and
  `:if-not-closed :recover` (`pv-open` takes no keys), which first
  closes the original under the same name if it is open, as
  `%rst-open-hub` does. Grep the suite's directory for both names
  first.

- [ ] **Step 2: Write the failing test, on disk.**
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
  "mine")`; `(pcd-op-count g2)` is 2; `resync-needed.dat` is in the
  copy. Then the sync's stand-in: `(pv-ship g2 a (pv-data "a2" 1
  0))`, and the titles are `("a2" "b-mine" "mine")`.

- [ ] **Step 3: Write the failing test, in memory.**
  `a-memory-device-s-files-beside-its-image-are-restored`: a memory
  device (`pcd-memory-device #'graph-db::make-memory-graph`) in the
  boot `"boot-a"`. In order: `(pv-ship g a ...)`;
  `(graph-db::checkpoint-memory-graph g)`; an own `pv-doc` "mine";
  the checkpoint again (this one's copy has no `pull-pending.dat`:
  the first took the marker up after its copy); an own update of
  `a`'s title; a lost pull `(pv-ship g b ...)`. The copy
  (`with-rst-copy`), in which the vector segment's file beside the
  image is torn as `%rst-mem-tear` tears it; the open in the boot
  `"boot-b"`.

  Expected: a `store-restored-warning`; `a` has the own edit; `b` is
  not there; `resync-needed.dat` is there; `(pcd-op-count g2)` is 2.

- [ ] **Step 4: Run.** `tests/run-suite.sh store-restore-suite`.
  Expected: both fail at the warning (no restore).

- [ ] **Step 5: The marks, then the restore.**
  - `transactions.lisp`: `%mark-device-restored`, beside
    `note-peer-pull-pending`. `peer-resync-needed-file`'s docstring:
    also a device that was restored.
  - `graph.lisp`, in `%open-graph-1`, right after the `id` of the
    restore or of the note is known, and `memory-graph.lisp`, in
    `open-memory-graph`, right after `restored` is known:
    `(when (and id (or (eq peer-role :device) (%device-store-p
    location))) (%mark-device-restored location))` (decision 4's
    cut restore).
  - `store-restore.lisp`: `%device-store-p` also knows
    `resync-needed.dat`. In `restore-at-open` the two lines `(not
    device-p)` and `(not (%device-store-p location))` become `(or
    device-p (not (%device-store-p location)))`. Both docstrings say
    what is so now: a device's files are restored for an opener that
    is a device, and for no other.

- [ ] **Step 6: Run.** Expected: both pass. Unit 3's
  `a-device-is-not-restored-yet` and
  `a-memory-device-is-not-restored-yet` now fail. The first becomes
  `a-device-without-a-checkpoint-opens-as-before` (the same store
  with no `checkpoint-graph`: a `files-not-trusted-warning`, no
  `store-restored-warning`, no `resync-needed.dat`); the second is
  replaced by step 3's test.
  `a-devices-store-is-not-restored-in-another-role` passes
  unchanged.

- [ ] **Step 7: The marks survive a kill, and a cut restore.**
  - `a-restored-device-is-marked-by-the-open-after-a-kill`: a device
    on disk whose checkpoint has no `pull-pending.dat` (own nodes
    only before it) and a lost pull after. The open of the copy is
    cut by `*restore-cut*` after the restore's last step (a `throw`,
    as `restore-cut-at-each-step` does), so that the restore is
    whole and no mark is down; assert that neither file is there.
    The second open of the copy finds both down and gives the
    `store-restored-warning`. Seen to fail when step 5's `when`
    looks at `restore-at-open`'s value alone, and again with each
    of the two files left out of `%mark-device-restored`.
  - Its memory twin, `a-restored-memory-device-is-marked-by-the-
    open-after-a-kill`, on step 3's store.
  - `a-device-s-cut-restore-finished-in-another-role-is-marked`: a
    device on disk that pulled before its checkpoint and has no op
    of its own (an open in another role refuses a store with a
    peer's op to finish, #10115); the restore is
    cut at step 2; the copy is then opened as a plain store with
    `:if-not-closed :recover` (`%pf-open-as`'s way, with this
    schema's name) and closed; both marks are in the copy.

- [ ] **Step 8: The Review Focus tests.**
  - `a-restored-device-s-indexes-are-built-again` (1): in the schema
    of `tests/peer-unique-tests.lisp`, on a store made and opened
    with `%pf-make` and `%pf-open` as a device, `*rst-left*` bound
    by hand. The device makes a `pu-user` of its own with the
    `email` `"v1"` (`email` is unique in the whole store; `code` is
    by origin); `(checkpoint-graph g)`, whose copy has no
    `pull-pending.dat`; the hub's edit of that node to `"v2"`, built
    by hand as a second `apply-peer-create-writes` of the same id,
    as `a-node-shipped-again-frees-its-old-unique-value` does; the
    device's own edit to `"v3"`; power loss; open. Then a new
    `pu-user` of the device with `"v1"` commits, and one with `"v3"`
    is refused as a duplicate. Seen to fail with `pull-pending.dat`
    left out of `%mark-device-restored`.
  - `a-restored-device-pushes-from-where-its-log-begins` (2): a
    device with a small `graph-db::*log-segment-size*` (`%tl-with`),
    so that each own op closes a segment. In order: own ops 1 to 3,
    none acked; `(checkpoint-graph g)`, whose copy holds the
    push-ack of before any ack; `(graph-db::persist-peer-push-ack
    ...)` to the third op's id (read its arguments); own op 4;
    `(graph-db::retire-log g)`, and an assertion that the log now
    begins above op 3 (a device's floor is the lowest of its mark,
    its checkpoint's id and its push-ack). Power loss; open: the
    restored push-ack is below where the log begins.
    `(pcd-op-count g2)` returns 1 without a signal.
  - `a-restored-device-stays-marked-across-a-clean-close`: after
    step 2's open, `(close-graph g2)` and a plain
    `(pv-open #'open-graph copy)`: `resync-needed.dat` is there.
  - `a-view-over-an-edge-whose-end-is-gone-is-built` (5): in a
    schema of the test's own (its graph name and classes grepped
    for first) with a view over an edge class whose map function
    yields the title of the edge's `to` vertex, or `"gone"` when
    there is none (read `def-view`'s form in `examples/example.lisp`):
    the device makes a vertex of its own and takes its checkpoint,
    ships in a vertex, makes its own edge to it, power loss, open.
    The view holds one row, `"gone"`.

- [ ] **Step 9: Run.** `tests/run-suite.sh store-restore-suite`, then
  `checkpoint-suite`, `peer-vector-suite`, `memory-log-suite`,
  `memory-graph-suite`, the suites of `tests/peer-unique-tests.lisp`,
  `tests/peer-compact-tests.lisp` and
  `tests/peer-cut-pull-tests.lisp`. Expected: all pass.

- [ ] **Step 10: CHANGELOG** (Added: a device's store is restored),
  **commit.**

### Task 3: What moves a device's files keeps the mark

**Files:**
- Modify: `backup.lisp`; `peer-streaming.lisp` if the memory test
  says so
- Test: `tests/peer-compact-tests.lisp`

- [ ] **Step 1: Write the failing tests.**
  - `a-compacted-device-is-still-marked-for-a-full-sync`: a device
    on disk (`with-pv-device`) with a shipped node and no own op to
    push; `resync-needed.dat` put down by
    `(graph-db::%mark-device-restored dir)`; `(compact-device g)`;
    the file is in the compacted store's directory.
  - Its memory twin with `pcd-memory-device`.
- [ ] **Step 2: Run.** `tests/run-suite.sh` with the suite of
  `tests/peer-compact-tests.lisp`. Expected: the disk test fails
  (`migrate-graph` carries `+peer-sidecar-files+`, which lacks the
  name). The memory test's result is not known from reading: if it
  passes, say so in the ledger and keep it.
- [ ] **Step 3:** `"resync-needed.dat"` joins
  `+peer-sidecar-files+` in `backup.lisp`; the memory arm of
  `compact-device` carries it if step 2 showed it does not.
- [ ] **Step 4: Run** that suite, and the suite of
  `tests/store-migration-tests.lisp` and `backup`'s (find it by
  `+peer-sidecar-files+` in `tests/`). Expected: all pass.
- [ ] **Step 5: CHANGELOG, commit.**

### Task 4: The real pair

**Files:**
- Test: `tests/peer-replication/schema.lisp`, `device.lisp`, `hub.lisp`

- [ ] **Step 1: A slot to edit.** `p-inspection` has `name`, which
  the hub's phase 3 rewrites, and `disclosable`, which its export
  reads. Add a third slot, `note`, in `schema.lisp`, which both
  ends load.

- [ ] **Step 2: The phase.** In the device's script, for the device
  on disk (no `REPL_DEVICE_MEMORY`), beside the "LOST PULL" block:
  1. After phase 1 is verified: `(checkpoint-graph g)`. The
     checkpoint holds Item-1, which phase 2 purges, as the memory
     block's image does.
  2. After the last phase and before the close: an own edit of the
     inspection's `note`; then a copy of the store's directory as it
     is (`graph-db::%copy-directory-tree`), and the close.
  3. The copy is opened as in another boot of the machine, with
     `:if-not-closed :recover` and the device's keys.
     `graph-db::boot-identity` is `notinline`: the script swaps it
     with `(setf fdefinition)` around this one open, as the suites'
     `with-cj-boot` does.
  4. Checks: a `store-restored-warning` was signalled; before the
     sync Item-1 is there again and the inspection has the own
     `note`; after `(peer-sync g2)` the depot and the inspection are
     there, Item-1 is not, the inspection has the own `note` and the
     `name` of the hub's phase 3, and `resync-needed.dat` is gone.
  5. In `hub.lisp`, the wait for `device-done` goes from its default
     of 60 seconds to 180: the phase adds a copy, a restoring open
     and two sessions.

- [ ] **Step 3: Run.** `tests/replication-runs.sh here`. Expected:
  four lines `ok RUN (N checks)`, the peer run's count higher by
  this phase's checks. Seen to fail once with
  `%mark-device-restored`'s `resync-needed.dat` left out (Item-1
  stays).

- [ ] **Step 4: Commit.**

### Task 5: The manual, coverage, the handoff

- [ ] **Step 1: Docs**, as the Files section lists them. The manual's
  "The restore at an open": a device is restored; what its replay
  does with a node that is gone; the full sync that follows; the
  dangling edge and what a view function must stand; decisions 7, 9
  and 10. The peer chapter's lost pull: the edited node is in the
  scans (decision 1).
- [ ] **Step 2: File the issue** for decision 9 (search first), under
  the tracker #10085 and on board 6; and one for the filtered
  slave's `reconcile-slave-write`, which brings back a node that one
  transaction made and deleted (found by the builder's check; not
  this unit's).
- [ ] **Step 3: Coverage.** `tests/coverage.sh` with `COVER_SUITES`
  of the suites this plan names, then `tests/coverage-report.py
  changed DIR checkpoints-3-10120`. Each line it lists gets a test
  or a reason.
- [ ] **Step 4: Mutations.** Each of: the `tx-delete` arm, the
  `tx-update` arm, the table of ids (for a kept create, and for a
  converted update), each of the two bindings, the `or device-p` in
  `restore-at-open`, each of the two marks, each of the two opens'
  `when` and its `%device-store-p` half, the new name in
  `%device-store-p` and in `+peer-sidecar-files+`. Every one is
  caught by a test, or gets one.
- [ ] **Step 5:** `tests/check-build-warnings.sh`; `posix-suite`
  (unit 2's lesson); the host-name grep.
- [ ] **Step 6: The whole-branch review**, one fresh reviewer, on
  `git diff checkpoints-3-10120...HEAD`; one fix pass.
- [ ] **Step 7: The "Built" section** of this plan, the handoff on
  #10121 (`Ready for review:`), `Where this stands:` on #10085.

## Built (2027-01-02)

Built in one session (executing-plans), tasks 1 to 5, with one fresh
review of the whole branch and one fix pass. The branch also holds the
merge of `fix-restore-ci-10120`, the fixes for unit 3's red CI, which
is not this unit's.

**What differs from the plan above:**

1. **The end of a full sync after a lost pull builds the views and
   the vector segments once more** (`finish-lost-pull-resync`; not in
   the plan). Review Focus 5's test showed why: a view's rebuild takes
   edges by liveness, so the open's repair left out an edge whose end
   was missing, and nothing put it back when the sync shipped the end.
   A memory device that lost a pull had the same gap. The first build
   of it rebuilt every index; the review showed that the unique,
   secondary and spatial rebuilds empty their index under readers, so
   it is the two that stand readers. The unique and spatial gap is
   #10132. A view's function that signals there is logged and leaves
   the mark.
2. **Decision 1 was wrong in one point.** "On disk a replay that is no
   restore never meets a node that is gone" does not hold after a
   power loss with no usable checkpoint. A write that had to be
   reconciled now marks the store for a full sync itself, restore or
   none.
3. **Review Focus 5** expected one row "gone" in the view after the
   open. A reader leaves out an edge whose end is missing; the test
   now says that, and that the row is right after the sync's end.
4. **Tasks 2 and 3 of the first draft are one task**, as the builder's
   check asked; the compaction is task 3. Its memory half needed no
   change: a memory device's compaction kept the mark already.
5. **The rule is bound to its graph** (`*reconcile-absent-writes*`
   holds the graph), and returns whether it changed a write.

**Verified on the final tree (472ee0d5, Linux, SBCL):** 32 suites
green, among them `store-restore-suite` (438), `peer-vector-suite`
(75), `memory-log-suite` (340), `peer-compact-suite` (145),
`peer-cut-pull-suite` (40), `checkpoint-suite` (2,954), `commit-plan-
suite` (1,000), `posix-suite` and `scratch-cleanup-suite`; they are
every suite whose tests call a function the unit changed, and the two
that read the sources. `tests/replication-runs.sh here`: four runs
pass, the peer run with its restore phase (27 checks).
`tests/check-build-warnings.sh`: none. Twenty mutations in seven
batches, each caught by its test. Coverage of the changed lines was
read before the review (one unreachable arm, removed); it was not run
again after the fix pass, whose lines the mutations cover.

**Not run:** Windows (#10127), macOS (#10128), ECL, CCL, the whole
main suite (CI's at the push). **No test:** a node that the replay
made going through a real full sync with a hub; a reader running
against the sync's last rebuild; the rule's scope to its graph.

**Issues filed:** #10130 (the origin of a node the replay makes),
#10131 (a filtered slave keeps a node that one transaction made and
deleted), #10132 (unique and spatial indexes after the full sync).
The review's findings and what was deferred are in the comment of
2027-01-02 on #10121.
