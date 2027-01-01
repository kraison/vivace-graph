# The Restore at an Open, and the Count: Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** An open that has reason not to trust a store's files, and is
told to recover, puts the store back from its whole checkpoint and
replays the log above it, on disk and in memory, for a plain store, a
master, a slave and a hub (#10120, unit 3 of the checkpoint design,
#10082; tracker #10085). A device's restore is unit 4.

**Architecture:** One new file, `store-restore.lisp`, holds what an
open finds before it reads anything of the store, the check of a
checkpoint, and the restore by the design's steps. `open-graph` and
`open-memory-graph` call it at their head and then go on as the open
after a kill, with two differences that this plan names: the counts
are scanned, and a replay adopts a class the restored schema lacks.
The count of changes without a log record sits in `store-gate.lisp`,
beside the gate its writers pass. The refusal for a store with no
whole checkpoint is built behind a switch that stays off until unit 5.

**Tech Stack:** Common Lisp (SBCL first; `#+ccl`, `#+ecl` arms kept),
FiveAM, unit 2's copy (`%copy-held-files`, `%held-files`,
`flush-store-files`, `%sweep-checkpoints`), unit 1's marker
(`store-stop-kind`, `with-cj-boot` in the tests), TLA+ (`docs/tla/`).

**Spec:** `docs/superpowers/specs/2026-12-31-checkpoints-design.md`,
sections 6, 8, 9, 10, 14 and 16 (points 13 to 15). The facts are in
`docs/superpowers/notes/2026-12-31-checkpoints-audits.md` (Part 1 for
the changes without a record, Part 2 for the open's steps; its line
numbers are old: find each function by name), in the comment on
#10120 of 2027-01-01 (what unit 2 set aside for this unit), and in
the builder's check of this plan, also on #10120.

**Status:** built 2027-01-01; see "Built" at the end.

## Global Constraints

- Lisp: spaces only, 80 columns, terse comments that point to the
  spec or the issue.
- No host names in any file, commit message or issue text.
- Never weaken a test. Each new test is seen to fail with its fix
  removed before it is trusted. Two of unit 2's tests state what
  decisions 4 and 12 change, and are changed with them; task 2 and
  task 7 name them.
- Run the suites a task names with `tests/run-suite.sh SUITE`, one at
  a time; a run over ten minutes in `systemd-run --user`. Never the
  whole main suite by hand.
- `linear-hash.lisp` and `bplus-tree.lisp` are not touched.
- A special variable that `graph.lisp` reads is `defvar`ed in
  `globals.lisp`; a macro that `views.lisp` or `txn-log.lisp` uses is
  defined in `store-gate.lisp` or earlier.
- A function added to `posix.lisp` gets its twin in `win32.lisp`.
- Windows, ECL, CCL and macOS are not run in this unit.
- One commit per task, with the session's attribution lines. The
  CHANGELOG entry is written in the task that changes behaviour, the
  manual and the figures in the last task.
- Nothing is merged or pushed without Kevin's word.

## What this unit decides (mine, for Kevin to see)

The first seven change what an open answers, what the design said, or
what unit 2 built.

1. **An open restores when all of these hold:** it was given
   `:if-not-closed :recover` by its caller; the files are not trusted;
   the store has a whole checkpoint that passes a check; the log
   starts at or below that checkpoint's id; and no change without a
   record was begun since the checkpoint. The restore replaces the
   store's files by the checkpoint's, and the open then replays the
   log above it. It signals `store-restored-warning` last, with the
   checkpoint's id and how many records it replayed.
2. **"Not trusted" is:** a marker of another boot, or a machine with
   no boot identity (unit 1's `:power-loss`); a log in doubt, once the
   machine has restarted (decision 3); or `checkpoints/restoring`, the
   note of a restore that was cut.
3. **A store whose log is in doubt is restored only after the machine
   has restarted.** The note gets the boot's identity, as the marker
   has. In the boot in which a flush failed, the system may still show
   records it never wrote, and a replay would build on them; there the
   open refuses as now (`log-behind-data-error`). An older engine's
   note, which is empty, reads as this boot's. Today no open of such a
   store succeeds at all.
4. **Four files are not restored, and leave the set a checkpoint
   holds:** a hub's `conflicts.dat` and `rejections.dat`,
   `policy.dat`, and `migrations.sexp`. Each is the store's record of
   something that is not in the log, each is written whole by a
   rename, and none names an address in another file. Like
   `disclosed/` since unit 2, each write is flushed (the temporary
   file, then the directory), and the migration record's write first
   flushes the commit log, so that it never says more than the log
   holds. A restored store then has them as the power loss left them.
5. **After a restore the counts are scanned and every vector segment
   is built again from its nodes, after the replay.** The open after a
   kill trusts a count journal of this boot and skips the counts of
   every replayed record but the last; after a restore neither holds.
   A segment in a checkpoint was copied while in use and reads as not
   closed cleanly. On a store with large segments this is the longest
   part of a restore; not measured.
6. **Three changes end with a checkpoint, and count until it is
   whole** (the design's kind 2): `reset-vector-segment`,
   `delete-view`, and `replay` of a dump into an open store. Each
   holds the store's writers for a copy before it returns. A restore
   from before one refuses (`unlogged-change-error`, restart
   `restore-anyway`), which can only happen in the moments between
   the change and its checkpoint. **Nothing is of kind 3** (counts,
   and no more): `policy.dat` is not restored (decision 4), and a
   class created at run time is brought back by the open, which the
   builder's check showed. Task 1 has the table.
7. **A memory graph's checkpoint copies the files beside its image
   first, then writes the image** (unit 2 did it the other way
   round). A cut between the two then leaves those files ahead of the
   image, which is what a kill leaves a memory graph in at any time,
   and its open's replay already stands it. The other order left the
   image ahead, with ops in it whose stamps and ids were in no file.
8. **A class that a store adopts from another store's declaration is
   adopted again by the replay.** A record of a node whose type the
   restored schema lacks looks the type up in the registry and
   instantiates it before the node is decoded; today such a record
   fails the open, at every open.
9. **The restore checks the checkpoint it is about to use**: its mark
   file holds its id, and `heap.dat`, `indexes.dat`, `schema.dat` and
   each table's files are there and open. It cannot see a file that
   was cut short after the checkpoint was flushed: a checkpoint has no
   list of lengths. A checkpoint is not compared with the store's
   mark, which after a power loss can be behind.
10. **Without such a checkpoint nothing changes yet.** The open warns
    (`files-not-trusted-warning`) and goes on as after a killed
    process, as it has since unit 1. The refusal
    (`no-whole-checkpoint-error`, restart `trust-files`) is built and
    tested behind `*refuse-untrusted-files*`, NIL until unit 5.
11. **The files that were not trusted are deleted before the copy**,
    and only the names a checkpoint holds. The restore first asks for
    the room the copy needs beyond what the deletion frees, and
    refuses before it touches anything (`disk-room-low-error`).
12. **The marker of this boot is written before the restore's note is
    taken away**, not after (the design's step 4): a store with no
    marker, whose log fell in doubt after a close, would otherwise
    read as closed cleanly for a moment, and a clean open replays
    nothing.
13. **The replay applies each record as it reads it.** Today it
    gathers every record above the mark in memory first, and the log
    above a checkpoint has no bound until unit 5.
14. **A replay raises a peer's Lamport counter** from each record it
    applies, and an open raises it to the highest stamp among the
    rejections it kept: a hub raises it for an op it refuses, which
    has no record.
15. **A make refuses a directory that holds `checkpoints/restoring`**:
    a store put there over a half-restored one would be replaced by
    the old checkpoint at its next open.
16. **A device is left as it is until unit 4**, on disk and in
    memory: an open of a device's store that does not trust its files
    warns and goes on as today.
17. **Not decided here, and named in the manual:** a machine with no
    boot identity restores after every kill, since unit 1 reads that
    as a power loss; a file of the store that was a link comes back
    as a plain file; a dump's header does not get the mark (the
    design's section 11), which goes with unit 5.
18. **`Commit.tla` gets the disk's checkpoint, a power loss that
    scrambles the files and is followed by an open, the restore and
    the count; the model-based test is new.** The model's states grow
    from about 84 million; its run time is measured in task 9 and a
    smaller configuration is chosen if a run passes an hour.

## Review Focus

Each line is pinned by a test in the task named.

1. A power loss during the restore itself, after each of its steps,
   is met by the next open, which ends with the same store (task 5:
   `restore-cut-at-each-step`).
2. The counts of a restored store are those of a scan, also when the
   restore is made in the boot that stamped the checkpoint's journal
   (task 5: `a-restored-stores-counts-are-a-scans`).
3. The log starts above the checkpoint's id, because an older engine
   opened the store in between: no restore, and the open says why
   (task 4: `a-log-that-starts-above-the-checkpoint-is-not-used`).
4. No id of the log is issued again after a restore (task 5:
   `a-restored-store-draws-ids-above-its-log`).
5. A store restored twice from the same checkpoint, with commits
   between the two, holds every commit (task 5:
   `restore-again-after-more-commits`).

## Files

- Create `store-restore.lisp` (after `"checkpoint"` in `graph-db.asd`).
- Create `tests/store-restore-tests.lisp` (suite
  `store-restore-suite`, registered after `"checkpoint-tests"`),
  `tests/restore-model-tests.lisp` (suite `restore-model-suite`),
  `tests/restore-model-run.sh`.
- Modify: `globals.lisp`, `store-gate.lisp`, `store-flush.lisp`,
  `checkpoint.lisp`, `commit-log.lisp`, `graph.lisp`,
  `memory-graph.lisp`, `transactions.lisp`, `count-journal.lisp`,
  `segment.lisp`, `vertex.lisp`, `edge.lisp`, `schema.lisp`,
  `views.lisp`, `txn-log.lisp`, `store-migration.lisp`,
  `shadow-store.lisp`, `peer-merge.lisp`, `peer-streaming.lisp`,
  `conditions.lisp`, `package.lisp`, `graph-db.asd`,
  `tests/checkpoint-tests.lisp`, `tests/store-gate-tests.lisp`,
  `docs/tla/Commit.tla`, `docs/tla/README.md`.

Helper names in the tests begin `%rst-` and `%rm-` (`%rs-` is taken);
grep `tests/` for both before the first one is written.

---

### Task 1: Every change without a record, sorted

**Files:** none changed; the table goes on #10120 and into this
plan's "Built" section.

- [ ] **Step 1:** The table below is mine after the builder's check.
  For each row, read the function once more and confirm that an open
  of the restored store, followed by the replay, leaves what the row
  says. A row that turns out to lose something unseen stops the
  unit: it goes to Kevin with the row.

| Change | What a restore does about it |
|---|---|
| a declared index, unique constraint, count index, view or spatial index built, rebuilt or dropped; a view moved to another backend | the open builds what is declared and the files lack; a root file names addresses in the `indexes.dat` of the same checkpoint |
| a class declared in source, or created at run time with a default store | `update-schema` at the open, from the image's metadata; after a restart of the image, `materialize-schema` from the system directory's manifest |
| a class adopted from another store's declaration | the replay adopts it (decision 8) |
| `open-graph :keep-revisions` | the next open passes its own |
| a vector segment built, presized or rebuilt | rebuilt after the replay (decision 5) |
| `reset-vector-segment` | ends with a checkpoint (decision 6): a restore from before it would rebuild the segment at the old width and fail on the first vector of the new |
| `delete-view` | ends with a checkpoint |
| `replay` of a dump into an open store | ends with a checkpoint; at a make (`:replay-txn-dir`) there is no checkpoint to be behind |
| `gc-heap`, `compact-vertices`, `compact-edges` | the open after a kill collects; a compaction lost is harmless |
| the counts | scanned (decision 5) |
| the migration record, the policy, a hub's conflicts and rejections, `disclosed/` | not restored (decision 4, unit 2) |
| a peer's field stamps, node origins and applied ops | each is in the op's record, and the replay applies it |
| a peer's Lamport counter | the replay, and the rejections kept (decision 14) |
| a device's pull, its cursor and its ack | unit 4 |
| a shadow swapped in; a migration's backup | the copy leaves `checkpoints/` out (unit 2) |
| `restore-system` | the generation put in place has its own checkpoint, which goes with its own log: kept |
| `compact-device` | on disk the store is made again; in memory `checkpoints/` is deleted (unit 2) |

- [ ] **Step 2:** Post the table as confirmed on #10120.

### Task 2: What is not restored

**Files:** `store-flush.lisp`, `peer-merge.lisp`,
`store-migration.lisp`, `store-gate.lisp`,
`tests/store-restore-tests.lisp`, `tests/checkpoint-tests.lisp`,
`tests/store-gate-tests.lisp`.

- `conflicts.dat`, `rejections.dat`, `policy.dat` and
  `migrations.sexp` join `*unheld-names*`; `policy.dat` leaves
  `*gate-free-names*`.
- `replace-peer-file` and `write-store-migration-record` flush their
  `.tmp` before the rename and the directory after, as
  `write-disclosure` does. `write-store-migration-record` gets an
  optional graph: with an open one it flushes the commit log first.
- Unit 2's `memory-close-of-a-hub-in-session` reads
  `checkpoints/<id>/rejections.dat`: it reads the store's own
  instead, and `lamport.dat` from the checkpoint as now. Unit 2's
  tests that list `policy.dat` among the gate-free names follow.

- [ ] **Step 1: the failing tests:**
  `four-files-are-not-in-a-checkpoint` (a hub with a conflict, a
  rejection, a policy and a migration record: none is in
  `checkpoints/<id>/`, and the close's walk passes them over);
  `each-is-flushed-at-its-write` (`with-flushes-recorded`: the
  temporary file, then the directory);
  `the-migration-record-follows-the-log` (at `:relaxed`, the log's
  flush comes before the record's rename).
- [ ] **Step 2:** run; expected: each fails.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** `store-restore-suite`, `checkpoint-suite`,
  `store-gate-suite`, `store-flush-suite`, `store-migration-suite`,
  `peer-conflict-suite`, `peer-recovery-suite`: green.
- [ ] **Step 5:** CHANGELOG; commit.

### Task 3: The count

**Files:** `store-gate.lisp`, `checkpoint.lisp`, `segment.lisp`,
`views.lisp`, `txn-log.lisp`, `tests/store-restore-tests.lisp`.

**Interfaces, produced** (in `store-gate.lisp`):

```lisp
(defun unlogged-count (location &key held))
;; => the count in tx/unlogged, or with HELD in unlogged.dat; 0 for a
;; file that is not there
(defun call-with-unlogged-change (function graph))
(defmacro with-unlogged-change ((graph) &body body))
;; tx/'s count raised and flushed; BODY past GRAPH's gate; the held
;; file's raised past the gate on every way out of BODY; then
;; CHECKPOINT-GRAPH, and only then the return
(defun settle-unlogged-count (location))
;; the held file's := tx/'s: an open after a kill, and a restore
```

- `tx/unlogged` is eight octets written in place and flushed, with
  `tx/` flushed when the file is made (as the log's notes are made).
  `unlogged.dat` is a held file, written only past the gate.
- A change that signals still raises the held count: what it wrote
  part way is in the files, and the next checkpoint copies it.
- `reset-vector-segment`, `delete-view` and `replay` on an open store
  run under `with-unlogged-change`. `replay` at a make does not.
- A `checkpoint-graph` that signals at the end of a counted change
  (no room, a stopped store) lets its condition through: the change
  is made, and the counts are equal.

- [ ] **Step 1: the failing tests:** `count-starts-at-nothing`;
  `an-unlogged-change-raises-both-and-ends-with-a-checkpoint` (tx/'s
  is flushed before the body runs; the checkpoint's `unlogged.dat`
  holds the new count; the function returns after the checkpoint is
  whole); `a-change-that-fails-leaves-the-counts-equal`;
  `each-counted-change-counts` (the three raise it by one; an
  `ensure-index`, a `gc-heap`, `create-vertex-type`,
  `set-store-recovery-policy` and a commit by none);
  `a-replay-at-a-make-counts-nothing`;
  `an-open-after-a-kill-settles-the-count`;
  `gate-holds-a-counted-change`.
- [ ] **Step 2:** run; expected: undefined names.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** `store-restore-suite`, `store-gate-suite`,
  `checkpoint-suite`, `segment-suite`, `view-suite`: green.
- [ ] **Step 5:** CHANGELOG; commit.

### Task 4: What an open found, and the checkpoint's check

**Files:** `store-restore.lisp`, `globals.lisp`, `commit-log.lisp`,
`conditions.lisp`, `package.lisp`, `graph.lisp`,
`tests/store-restore-tests.lisp`.

**Interfaces, produced:**

```lisp
(defun store-open-finding (location))
;; => :RESTORING, :POWER-LOSS, :LOG-IN-DOUBT, :LOG-IN-DOUBT-NOW,
;; :KILLED or :CLEAN, the first that holds, and for :RESTORING the
;; id in the note
(defun log-starts-above-at (directory))
;; for the log in DIRECTORY, which is not open: what
;; COMMIT-LOG-STARTS-ABOVE would answer, or NIL when it has no
;; segment.  Reads; writes nothing
(defun usable-checkpoint (location))
;; after %SWEEP-CHECKPOINTS: the id of LOCATION's whole checkpoint
;; when it passes decision 9's check, the log has no segment or
;; starts at or below it, and the counts are equal; else NIL and why:
;; :NONE, :DAMAGED, :LOG-STARTS-ABOVE or :UNLOGGED-CHANGE
(defvar *refuse-untrusted-files* nil)      ; globals.lisp
(define-condition no-whole-checkpoint-error (error) ...)
;; location, found, why; restart TRUST-FILES
(define-condition unlogged-change-error (error) ...)
;; location, the two counts; restart RESTORE-ANYWAY
(define-condition store-restored-warning (warning) ...)
;; location, checkpoint id, records replayed
```

- The log's note (`%write-note`) holds the boot's identity.
  `:log-in-doubt` is a note of another boot; `:log-in-doubt-now` one
  of this boot or an empty one.
- `store-not-closed-cleanly-error`'s report for `:restoring` and for
  `:power-loss` says what `:recover` now does, and never to delete
  the marker.
- `%refuse-a-store-at` also refuses for `checkpoints/restoring`.

- [ ] **Step 1: the failing tests**, on stores copied while open and
  opened under another boot (`with-cj-boot`):
  `each-finding-is-told` (the six, and `:restoring` before the
  rest); `the-logs-note-knows-its-boot`;
  `log-start-is-read-without-opening` (equal to
  `commit-log-starts-above` of the same log opened, for one segment,
  several, and after a retirement; NIL for none; the directory's
  files are octet for octet as before);
  `a-whole-checkpoint-is-usable`;
  `a-damaged-checkpoint-is-not-used` (one of a table's files gone, a
  mark file that holds another id, `heap.dat` that cannot be opened:
  each `:damaged`);
  `a-log-that-starts-above-the-checkpoint-is-not-used` (the log is
  made to start above by an open of the copy with
  `graph-db::checkpoint-log-floor` swapped for one that answers NIL,
  as an engine before unit 2 would);
  `an-unlogged-change-since-the-checkpoint-is-seen`;
  `a-checkpoint-set-aside-is-found` (`<id>.old` and no `<id>`);
  `a-make-refuses-a-half-restored-directory`.
- [ ] **Step 2:** run; expected: undefined names.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** `store-restore-suite`, `commit-log-suite`,
  `store-flush-suite`, `open-hygiene-suite`, `commit-feed-suite`:
  green.
- [ ] **Step 5:** commit.

### Task 5: The restore of a store on disk

**Files:** `store-restore.lisp`, `graph.lisp`, `checkpoint.lisp`,
`count-journal.lisp`, `transactions.lisp`,
`tests/store-restore-tests.lisp`.

**Interfaces, produced:**

```lisp
(defun restore-from-checkpoint (location id &key except from-step))
;; nothing of the store is mapped.  1: the room is asked; the note
;; checkpoints/restoring, with ID, flushed.  2: the held files but
;; EXCEPT deleted.  3: the checkpoint's copied in, each flushed, and
;; the directories.  4: the marker of this boot, flushed; then
;; tx/log-in-doubt and the note deleted, flushed.  => ID
(defvar *restore-cut* nil)   ; tests: called with a step's number
```

In `open-graph`, with the caller's own `:if-not-closed`, after
`%recover-store-replacement` and before the migration record is
read:

1. `store-open-finding`. `:clean` and `:killed`: as now.
   `:log-in-doubt-now`: as now (`log-behind-data-error`).
2. `:restoring`: without `:recover`,
   `store-not-closed-cleanly-error` whose `found` is `:restoring`;
   with it, the restore from step 2 with the note's id.
3. `:power-loss` or `:log-in-doubt`, with `:recover`, for a store
   that is not a device's: `usable-checkpoint`. An id: the restore.
   `:unlogged-change`: `unlogged-change-error`, whose restart
   restores. Else, with `*refuse-untrusted-files*`:
   `no-whole-checkpoint-error`, whose restart goes on as today; and
   without it, as today.
4. A store that was restored is opened as after a kill, with the
   marker the restore wrote as the one found, and with: the counts
   owed a scan (`count-journal.lisp`: the restore sets what the
   journal's other boot sets); the vector segments not rebuilt before
   the replay but after it, each at the width its nodes then have;
   `settle-unlogged-count`; and `store-restored-warning` as the last
   thing `open-graph` does.

`replay-commit-log` applies each record as `map-commit-log` hands it
over; the last is known by the log's highest id, and the room is
asked from the segments' sizes.

- [ ] **Step 1: the failing tests.** A helper
  `(%rst-power-loss root copy &key damage)` copies an open store's
  directory, applies DAMAGE to the copy's held files (a function of
  the copy's root: ranges zeroed, a file cut short, a file put back
  from an older copy, a file deleted), and answers the copy, which is
  then opened under another boot. With it:
  - `a-power-loss-is-restored-from`: 200 commits, a checkpoint, 50
    more, a megabyte of `heap.dat` zeroed and `vertex/table.dat` cut:
    the open holds all 250 with their last values, and signals
    `store-restored-warning` with the id and 50.
  - the same for each damage, and with none.
  - `a-log-in-doubt-is-restored-after-a-restart`, and
    `a-log-in-doubt-of-this-boot-refuses-as-before`.
  - `restore-cut-at-each-step`: `*restore-cut*` leaves after each
    step by `throw`, after a copy of the directory where a power loss
    would come; the copy's next open, and the store's, each end with
    the 250. Its twin for a store that had no marker.
  - `restore-again-after-more-commits`;
    `a-restored-store-draws-ids-above-its-log`;
    `a-restore-leaves-the-log-and-the-rest` (`tx/`, `txn-log/`,
    `checkpoints/<id>/`, the four files of task 2 and on a hub
    `disclosed/` are octet for octet as they were);
    `a-restore-without-room-touches-nothing`.
  - `a-restored-stores-counts-are-a-scans`, under the checkpoint's
    own boot and under another.
  - `a-restored-stores-segments-follow-its-nodes`: vectors added
    after the checkpoint are found; and after a
    `reset-vector-segment` and vectors of another width, a power loss
    restores from the checkpoint that the reset took.
  - `a-store-with-every-kind-of-index-restores`: a declared index, a
    unique slot, a count, a view, a spatial slot and a vector slot
    each answer as a scan does.
  - `without-recover-nothing-is-restored`;
    `a-killed-store-is-not-restored`;
    `without-a-checkpoint-the-open-goes-on-as-today`, and with the
    switch on, `no-whole-checkpoint-error` and `trust-files`;
    `an-unlogged-change-refuses-the-restore`, and `restore-anyway`.
  - `a-long-log-is-replayed-without-being-held`: 20,000 records
    above the checkpoint are replayed with the most records alive at
    once counted by a swapped `%replay-record`: one.
  - each role: a master; a slave (it asks its master for what is
    above its log, through the stub of
    `tests/commit-feed-tests.lisp`); a hub (its conflicts and
    rejections are as the power loss left them).
  - `a-device-is-not-restored-yet`.
  - `a-migrating-open-does-not-restore-by-itself`: `open-graph` with
    `:if-migration-pending :migrate` and no `:recover` of the
    caller's refuses a store that is not trusted.
- [ ] **Step 2:** run; expected: each restore test fails.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** `store-restore-suite`, `checkpoint-suite`,
  `store-flush-suite`, `open-hygiene-suite`, `commit-feed-suite`,
  `recovered-log-suite`, `count-journal-suite`, `segment-suite`:
  green; `tests/commit-kill.sh` for the plain role and the memory
  one (a real kill at each step of a commit, with the new replay).
- [ ] **Step 5:** CHANGELOG; commit.

### Task 6: A peer's counter, and a class the replay adopts

**Files:** `transactions.lisp`, `peer-streaming.lisp`, `vertex.lisp`,
`edge.lisp`, `schema.lisp`, `memory-graph.lisp`,
`tests/store-restore-tests.lisp`.

- `%replay-record` of a peer's op raises the Lamport counter to the
  op's stamp, outside the id file's lock and with no gate (an open
  has none to close). An open of a hub raises it to the highest
  stamp among its rejections.
- Where a node's head is decoded for a replay
  (`deserialize-vertex-head`, `deserialize-edge-head`, reached from
  `load-tx-octets`; the twins are `%recover-transaction-file` and a
  lazy image's `%lznode->node`): a type id the store's schema lacks
  is looked up in the registry (`registry-ids-table`), its metadata
  found (`%find-registered-node-type`) and instantiated
  (`instantiate-node-type`), then decoded. An id the registry lacks
  signals as now.

- [ ] **Step 1: the failing tests:**
  `a-replay-raises-the-lamport-counter` (a hub's copy with
  `lamport.dat` put back from before its last ops; on disk and in
  memory); `a-rejection-raises-the-lamport-counter-at-an-open`;
  `a-replay-adopts-a-class-of-another-store` (a node of a class
  declared for store B is committed to store A after A's checkpoint;
  A is restored: the node is there and decodes; and its twin with
  no restore, a kill alone, which fails today).
- [ ] **Step 2:** run; expected: each fails.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** `store-restore-suite`, `peer-feed-suite`,
  `peer-recovery-suite`, `multi-graph-suite`, `runtime-schema-suite`,
  `memory-log-suite`: green.
- [ ] **Step 5:** CHANGELOG; commit.

### Task 7: A memory graph

**Files:** `memory-graph.lisp`, `checkpoint.lisp`,
`store-restore.lisp`, `tests/store-restore-tests.lisp`,
`tests/checkpoint-tests.lisp`.

- `%write-memory-checkpoint` copies the files beside the image
  first, then writes the image (decision 7). Unit 2's
  `memory-checkpoint-that-fails-leaves-no-half-copy` and
  `memory-close-takes-one` state the other order where they say
  which is written when: they follow.
- `open-memory-graph`, before it reads the schema: the finding; for
  `:power-loss`, `:log-in-doubt` or `:restoring`, a caller's
  `:recover` is not asked (a memory graph's open never refused an
  unclean store), a device is left alone (decision 16), and with a
  usable checkpoint the files beside the image are replaced from it
  (`restore-from-checkpoint` with `graph.img` excepted). The log is
  replayed above the image's position as now, over files that are at
  or ahead of it. An unlogged change signals `unlogged-change-error`
  here too.

- [ ] **Step 1: the failing tests:**
  `a-memory-graphs-other-files-are-restored` (a power loss that cuts
  `schema.dat` and a vector segment: the open holds every commit and
  the segment answers); `a-memory-checkpoint-cut-between-its-two`
  (the side copy is whole and the image is the older one: the open
  holds every commit, and a peer's stamps and applied ops are those
  of the log's end); `a-memory-restore-cut-at-each-step`;
  `a-memory-hub-restores`; `a-memory-device-is-not-restored-yet`.
- [ ] **Step 2:** run; expected: each fails.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** `store-restore-suite`, `checkpoint-suite`,
  `memory-graph-suite`, `memory-log-suite`, `peer-recovery-suite`,
  `peer-compact-suite`: green.
- [ ] **Step 5:** CHANGELOG; commit.

### Task 8: The model-based test

**Files:** `tests/restore-model-tests.lisp`,
`tests/restore-model-run.sh`.

- A model is the committed values by label. A run draws from: a
  commit (create, update, delete), `checkpoint-graph`, a clean close
  and open, a kill (the directory copied while open, opened under
  this boot), a power loss (the same under another boot, with a
  damage drawn from task 5's), a counted change, and a cut of a
  checkpoint or of a restore at a drawn step. After every open the
  store holds the model's values, and those alone.
- The seed is printed, and a failing run's steps are written to a
  file that `restore-model-run.sh SEED STEPS` plays again.

- [ ] **Step 1:** the test at 200 steps a backend (disk, memory), a
  fixed list of five seeds and one drawn; the script for a run of any
  length.
- [ ] **Step 2:** run it; a failure is a finding: a test of its own
  in `store-restore-suite`, the fix, and a line in "Built".
- [ ] **Step 3:** a run of 20,000 steps a backend in `systemd-run`;
  its result in "Built".
- [ ] **Step 4:** commit.

### Task 9: The TLA+ model

**Files:** `docs/tla/Commit.tla`, `docs/tla/README.md`,
`docs/tla/check-commit.sh`.

- For a store on disk: a checkpoint (the files and the mark with no
  commit under way), a floor of the log that respects it, a power
  loss that leaves the files any mix of old and new writes and is
  followed by an open (today the model's disk store ends "lost"), the
  restore in two steps (the files replaced; the marker and the note),
  and a counted change as one flag. The rule stays: after any fault
  and an open, the store holds the commits of the log on the disk,
  and those alone. A second rule: no restore is made from a
  checkpoint the log does not reach.
- [ ] **Step 1:** write the actions and the two rules; run
  `docs/tla/check-commit.sh` at the sizes `docs/tla/README.md`
  names, timed; past an hour, a smaller configuration with its
  bounds written in the README.
- [ ] **Step 2:** a mutation of the model for each rule (a restore
  that skips the count; a floor that ignores the checkpoint) is seen
  to violate it.
- [ ] **Step 3:** the README's table of what is modelled; commit.

### Task 10: The manual, the figures, the handoff

- [ ] **Step 1:** `docs/vivace-graph-v3-doc.org`: Chapter 11's
  "Checkpoints" gets the restore (what an open finds, when it
  restores, what it refuses and the two restarts, what is not
  restored, the three changes that end with a checkpoint, what
  decision 17 leaves); Chapter 3's paragraph on the marker and the
  API reference's `open-graph` say what `:if-not-closed :recover` now
  does; the conditions and the variable in the reference.
  `docs/architecture.md`: `unlogged.dat`, `tx/unlogged` and
  `checkpoints/restoring` in the disk table, the restore among the
  open's steps (the `diagrams` skill; render and look). `CLAUDE.md`:
  the marker's paragraph, the file count, how a test makes a power
  loss with damage. `tests/README.md`: the model-based test.
- [ ] **Step 2:** `tests/coverage.sh` on the suites this unit
  touched, `tests/coverage-report.py changed DIR experiment`; each
  line it lists gets a test or a reason.
- [ ] **Step 3:** each fix's test seen to fail with the fix removed:
  each row of task 4's check, each step of task 5, the scan of the
  counts, the segments' order, task 6's three, task 7's order.
- [ ] **Step 4:** the "Built" section of this plan; `Ready for
  review:` on #10120; the handoff, with what was not run (Windows:
  #10127; ECL; CCL; macOS; the whole main suite) and what was not
  measured (the restore's time for a large store, which is unit 5's
  with the rates).

## Built (2027-01-01)

Built in one session, task by task, with the plan's tests first where
the ledger does not say otherwise, and one fresh review of the whole
branch at the end.

### What differs from the plan

1. **The restore is called at the head of `%open-graph-1`**, not in
   `open-graph` before the migration record is read. The record is no
   held file any more (decision 4), so it is never torn, and `do-open`
   hands the caller's own `:if-not-closed` down as `:restore-p`.
2. **The findings' order** is `:restoring`, `:log-in-doubt-now`,
   `:power-loss`, `:log-in-doubt`, `:killed`, `:clean`: a flush that
   failed in this boot refuses whatever the marker says.
3. **A store with no whole log segment has no usable checkpoint**
   (`:log-starts-above`). An opened log always keeps a segment, so
   none means an engine without the log.
4. **Vector segments are rebuilt before the replay, as after any
   kill, and again after it only where a replayed vector did not
   fit** (`vector-dimension-mismatch`, `rebuild-mismatched-segments`).
   The plan said "after it". A restore that is cut and finished by a
   later plain open has no flag to go by, and this way needs none.
   The case it exists for is `restore-anyway` across a reset.
5. **The counts needed no code.** A restore always runs in a later
   boot than the one that stamped the checkpoint's count journal: the
   marker, or the log's note, must be of an earlier boot. So
   `prepare-count-recovery` scans already. `a-restored-stores-counts-
   are-a-scans` pins it and cannot be made to fail by this unit's
   code.
6. **One counted change of a store runs at a time**, under a lock of
   the graph held to the end of its checkpoint; and a counted change
   from inside a write of the store signals
   `checkpoint-inside-write-error` before anything is done.
7. **A migrating open that recovers by itself does not restore** and
   goes on as before, with the warning. The plan's test line said
   "refuses".
8. **A slave's restore is tested on its files**, not by an open
   against a stub master: its open after a restore is its open after
   a kill, which `commit-feed-suite` has.
9. **The adoption at a replay is bound to the replay's decode**
   (`*adopt-types-at-decode*`): a read must not write `schema.dat`.
   No "kill alone" twin: after a kill the schema's file holds the
   class.
10. **Three of the older units' tests state what decisions 4 and 12
    change**, beside the two the plan named:
    `tripwire-catches-a-whole-file-write` (the migration record and
    the rejections are no longer gated), and
    `a-memory-graph-s-open-after-a-power-loss-warns` and
    `a-memory-open-that-fails-keeps-the-power-loss-verdict`, each of
    which keeps its old case on a copy without `checkpoints/`.
11. **Tasks 4, 5's second batch and 7 were not seen red before their
    code**; each is seen to fail by mutation (below).

### What the tests found

- **A marker written under a base-string boot identity read as one
  with no boot** (`%write-marker-to`, unit 1's), so a power loss read
  as a kill. Found by the model-based test on its first run, on every
  seed. The machine's own identity is not such a string.
- **The TLA+ model's first run** found a `Kill` enabled in the torn
  state: a fault of the model as I had written it.
- **The first neighbouring run of task 2** found a third test of unit
  2 that stated the old answer (point 10).

### What CI found of unit 2 while this was built

`experiment` at 09da3376 is red on both lanes. Linux: one check,
`posix-suite`'s rule that every store delete goes through the store's
own function, on `checkpoint.lisp` (fixed: 241f9124 here, and on the
branch `fix-checkpoint-delete-10119`). The arm64 mac lane: 19 checks
in 8 tests; two are the tests' paths through a link (fixed: 83729acf,
same branch), and the rest is one thing, a checkpoint of a store on
disk that takes about 20 s there (#10128, open).

### Numbers

On the Linux development host, SBCL, final tree:

- `store-restore-suite`: 381 checks; `restore-model-suite`: 12 runs
  of 120 steps (six seeds, disk and memory).
- Sixteen neighbouring suites green on the final tree: posix 117,
  store-gate 364, store-flush 296, commit-log 424, segment 234,
  view 73, count-journal 322, memory-log 331, memory-graph 181,
  peer-recovery 234, peer-feed 291, open-hygiene 261, commit-feed
  309, store-migration 95, checkpoint 3,407.  Before the review's
  fixes also recovered-log 98, peer-compact 141, multi-graph 130 and
  runtime-schema 162.
- `tests/commit-kill.sh`, a real kill before each step: plain,
  memory, hub, and a checkpoint's steps for a memory graph, a memory
  hub and a memory device: all pass (before the review's fixes).
- The model-based test at 20,000 steps a backend, seed 424242:
  passes (on the tree before the review's fixes; run again on the
  final tree, see the handoff on #10120).
- `docs/tla/check-commit.sh 2 checkpoint`: four cases pass (17,502,
  1,091,282, 14,797 and 73,408 states), and three must fail and do
  (`Reaches`, `NothingUndone`, `Durable`).  Existing cases run again:
  the built one, a memory graph beside a slave, and the seven of the
  retirement.
- `tests/check-build-warnings.sh`: none.
- Mutations: 40 of this unit's fixes and orderings removed in three
  runs; each made its test fail, but the restore's delete step, for
  which a test was then written and seen to fail.

### What the review of the whole branch found

One fresh reviewer, who ran scratch experiments.  All of these are
fixed, each with a test seen to fail first:

1. **Critical: the restore replaced the store's files before it knew
   that the log above the checkpoint could be read.**  A fault in a
   segment that is not the last left the checkpoint's commits alone.
   `check-commit-log-readable` now reads the log through, with no
   write, before a file is replaced (`:log-damaged`).
2. **The counts after a restore in the boot that stamped the
   checkpoint's journal** (a volume opened on another machine and
   brought back): my ruling that they needed no code was wrong.
   `prepare-count-recovery :untrusted`.
3. **A device's store opened in another role was restored.**  A
   device is now known by its files once it has pulled or pushed.
4. **A restore whose open then failed left no trace.**  A second
   note, `checkpoints/restored`, and a line in the log; the open that
   completes says so.
5. **A change that was refused still counted**, and the only way on
   was `restore-anyway`.  A look before the count; `trust-files`
   beside it; `restore-anyway` lowers the count.
6. **A memory graph could be restored from a checkpoint older than
   its image** (unit 2's order could leave one).
7. **Tests that proved less than their names said**: the counts'
   (now with a count index, in the journal's own boot), the slave's
   (renamed for what it is), the log-in-doubt branch through an open,
   the reason an open gives, the order of the restore's flushes.
8. **The manual and the CHANGELOG** said five things the code did
   not do; corrected.

And the callers' audit, which the review found missing: two
recoveries replay a dump into a store they have just made.  As first
built each would have ended with a copy of the whole store.  **A
change without a log record now counts, and ends with a checkpoint,
only in a store that has a checkpoint.**

Left as they are, by ruling:

- **A log in doubt on a full disk is not restored**: the note cannot
  take its boot there and reads as this boot's.  The open refuses, as
  before this unit.
- **A device that has never pulled or pushed is restored when opened
  in another role**: nothing of it is outside its log.
- **The soundness check of a checkpoint is "its mark and its files
  are there"**; a file cut short after the flush is not seen.

### What has no test, and why

- The order inside the restore's last step (the marker before the
  notes go): no hook parts the two.
- A slave's open after a restore, against a master.
- `a-restored-stores-counts-are-a-scans` with a B+ tree backend; the
  reviewer ran five kinds of index on both backends by hand.
- Windows (#10127), macOS (#10128), ECL and CCL: not run.  By
  reading, on Windows `%flush-written` and `unlogged-count` are
  handed native strings in two places each, which a folder named
  with `^` would misread (#10127).
- The time a restore takes for a large store: #10122.
