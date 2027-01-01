# The Restore at an Open, and the Count: Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** An open that has reason not to trust a store's files, and is
told to recover, puts the store back from its whole checkpoint and
replays the log above it, on disk and in memory, for a plain store, a
master, a slave and a hub (#10120, unit 3 of the checkpoint design,
#10082; tracker #10085). A device's restore is unit 4.

**Architecture:** One new file, `store-restore.lisp`, holds the
decision an open makes before it maps anything (which row of the
design's table it found), the restore by the design's steps 0 to 4,
and the count of changes that have no log record. The open calls it
at its head and then goes on as the open after a kill, which is step
5. The refusal for a store with no whole checkpoint is built here
behind a switch that stays off until unit 5.

**Tech Stack:** Common Lisp (SBCL first; `#+ccl`, `#+ecl` arms kept),
FiveAM, unit 2's copy (`%copy-held-files`, `%held-files`,
`flush-store-files`, `%whole-checkpoint-ids`), unit 1's marker
(`store-stop-kind`, `with-cj-boot` in the tests), TLA+ (`docs/tla/`).

**Spec:** `docs/superpowers/specs/2026-12-31-checkpoints-design.md`,
sections 6, 8, 9, 10, 14 and 16 (points 13 to 15). The facts are in
`docs/superpowers/notes/2026-12-31-checkpoints-audits.md` (Part 1 for
the changes without a record, Part 2 for the open's steps; its line
numbers are old: find each function by name), and in the comment on
#10120 of 2027-01-01, which lists the states unit 2's build and its
review set aside for this unit.

**Status:** written 2027-01-01; waits for Kevin's approval.

## Global Constraints

- Lisp: spaces only, 80 columns, terse comments that point to the
  spec or the issue.
- No host names in any file, commit message or issue text.
- Never weaken a test. Each new test is seen to fail with its fix
  removed before it is trusted.
- Run the suites a task names with `tests/run-suite.sh SUITE`, one at
  a time; a run over ten minutes in `systemd-run --user`. Never the
  whole main suite by hand.
- `linear-hash.lisp` and `bplus-tree.lisp` are not touched.
- A function added to `posix.lisp` gets its twin in `win32.lisp`.
- A writer of a store's file enters the store's gate; the restore
  runs before the store has a graph object, so it has none to enter,
  and says so where it writes.
- Windows, ECL, CCL and macOS are not run in this unit.
- One commit per task, with the session's attribution lines. The
  CHANGELOG entry is written in the task that changes behaviour, the
  manual and the figures in the last task.
- Nothing is merged or pushed without Kevin's word.

## What this unit decides (mine, for Kevin to see)

The first five change what an open answers or what the design said.

1. **An open restores when all of these hold:** it was given
   `:if-not-closed :recover`; the files are not trusted (a marker of
   another boot, a machine with no boot identity, `tx/log-in-doubt`,
   or `checkpoints/restoring`); the store has a whole checkpoint; and
   its log starts at or below that checkpoint's id. It then signals
   `store-restored-warning` with the checkpoint's id and how many
   records it replayed, and returns the store.
2. **Without a whole checkpoint that the log reaches, nothing changes
   yet.** The open warns (`files-not-trusted-warning`) and goes on as
   after a killed process, as it has since unit 1; a store whose log
   is in doubt refuses as now. The refusal
   (`no-whole-checkpoint-error`, restart `trust-files`) is built and
   tested here behind `*refuse-untrusted-files*`, NIL until unit 5
   switches it on with the store's own checkpoints (the design's
   section 16, point 4).
3. **A store whose log is in doubt is restored too**, when it has a
   whole checkpoint and `:recover` was given. Today every open of it
   refuses (`log-behind-data-error`) and only a person can bring it
   back. Without `:recover`, and without a checkpoint, it refuses as
   now.
4. **A hub's `conflicts.dat` and `rejections.dat` are not restored.**
   They are the application's list of what to review, each is written
   whole by a rename, and a replay does not make them again. Like
   `disclosed/` they leave the set a checkpoint holds and are flushed
   at each write. A restored hub then has every conflict and
   rejection it recorded.
5. **After a restore every vector segment is built again from its
   nodes**, as after a kill: a segment in a checkpoint was copied
   while in use and reads as not closed cleanly. On a store with
   large segments that is the longest part of the restore. Not
   measured.
6. **The restore checks the checkpoint it is about to use**: each
   file of it opens, its mark file holds its id, and a table's four
   files are all there. One that fails is not used, and the open goes
   by point 2. A checkpoint is not compared with the store's mark:
   after a power loss the live mark can be behind (the comment on
   #10120).
7. **The files that were not trusted are deleted** before the copy
   (the design's choice 10), and only the names a checkpoint holds:
   `tx/`, `txn-log/`, `checkpoints/`, `disclosed/`, the two files of
   point 4 and the marker stay.
8. **Three changes count** (the design's section 8, kind 3), and a
   restore from before one refuses with
   `unlogged-change-error`, restart `restore-anyway`:
   `set-store-recovery-policy`, a class created at run time that no
   source declares (`create-vertex-type`, `create-edge-type`), and
   `delete-view`. **One ends with a checkpoint** (kind 2): `replay` of
   a dump into an open store. **The rest the open does again** (kind
   1) and do not count; task 1 has the table.
9. **A class that a store adopts from another store's declaration is
   adopted again by the replay** (kind 1): a record of a node whose
   type the restored schema lacks looks the type up in the registry
   and instantiates it before it decodes the node. If task 1 finds
   that the registry cannot name the class, the adoption counts
   instead (kind 3), and the plan's record says so.
10. **The count is two files of eight octets**: `unlogged.dat` among
    the held files, and `tx/unlogged`, which no restore touches. A
    change raises `tx/`'s first, flushed, makes its change past the
    gate, then raises the other. An open after a kill, and a restore,
    set the held file's to `tx/`'s.
11. **A replay raises a peer's Lamport counter** from each record it
    applies (the design's point 13), on every recovering open, not
    only after a restore.
12. **A memory graph restores the files beside its image**: its image
    is written whole and is trusted; after a power loss, or with
    `restoring` there, the files beside it are replaced from
    `checkpoints/<id>/`, whose id may be below the image's position
    (the image is written first). Its log is replayed above the
    image's position as now.
13. **A device is left as it is until unit 4**: an open of a device's
    store that does not trust its files warns and goes on as today,
    checkpoint or not.
14. **The whole-store replacements leave no checkpoint behind**: a
    shadow swapped in, `compact-device` on disk, `restore-system` and
    a migration's way back put other files in place, and the
    checkpoint the store had would be of the old ones. Task 6 checks
    each and deletes `checkpoints/` where it survives.
15. **A dump's header does not get the mark in this unit** (the
    design's section 11): it is no part of the restore, and goes with
    the manual in unit 5.
16. **`Commit.tla` gets the disk's checkpoint, a power loss that
    scrambles the files, and the restore**, and the model-based test
    is new: commits, checkpoints, kills and made-up power losses in a
    random order against a model, on disk and in memory. The test is
    in the main suite at a length of seconds; a longer run is a
    script.

## Review Focus

Each line is pinned by a test in the task named.

1. A power loss during the restore itself, after each of its steps,
   is met by the next open, which ends with the same store (task 4:
   `restore-cut-at-each-step`).
2. A checkpoint that is damaged (a file short, a file missing, a mark
   file of another id) is not restored from (task 3:
   `a-damaged-checkpoint-is-not-used`).
3. The log starts above the checkpoint's id, because an older engine
   opened the store in between: no restore, and the open says why
   (task 3: `a-log-that-starts-above-the-checkpoint-refuses`).
4. No id of the log is issued again after a restore: the next commit's
   id is above the log's last (task 4:
   `a-restored-store-draws-ids-above-its-log`).
5. A store restored twice from the same checkpoint, with commits
   between the two, holds every commit (task 4:
   `restore-again-after-more-commits`).

## Files

- Create `store-restore.lisp` (after `"checkpoint"` in `graph-db.asd`):
  what an open found, the checkpoint's check, the restore, the count.
- Create `tests/store-restore-tests.lisp` (suite
  `store-restore-suite`, registered after `"checkpoint-tests"`),
  `tests/restore-model-tests.lisp` (suite `restore-model-suite`),
  `tests/restore-model-run.sh`.
- Modify: `graph.lisp`, `memory-graph.lisp`, `transactions.lisp`,
  `store-flush.lisp`, `checkpoint.lisp`, `peer-merge.lisp`,
  `peer-streaming.lisp`, `shadow-store.lisp`, `views.lisp`,
  `runtime-schema.lisp`, `txn-log.lisp`, `backup.lisp`,
  `system-restore.lisp`, `conditions.lisp`, `package.lisp`,
  `graph-db.asd`, `docs/tla/Commit.tla`, `docs/tla/README.md`.

Helper names in the tests begin `%rs-` and `%rm-`; grep `tests/` for
both before the first one is written.

---

### Task 1: Every change without a record, sorted

**Files:** none changed; the table goes on #10120 and into this
plan's "Built" section.

- [ ] **Step 1:** For each row of the audit's Part 1 that is not a
  commit with a record, and each item of the design's point 15, read
  the function and answer: does an open of the restored store do it
  again; if not, what is lost. The rows I expect, each to confirm or
  correct against the code:

| Change | Kind | Why |
|---|---|---|
| a declared index, unique constraint, count index, view or spatial index built, rebuilt or dropped | 1 | the open builds what is declared and the files lack |
| a class declared in source for this store | 1 | `update-schema` at the open |
| a class adopted from another store's declaration | 1 | the replay adopts it (decision 9) |
| a class created at run time | 3 | nothing declares it |
| `delete-view` | 3 | the restore brings the view back and nothing drops it again |
| a vector segment built, presized, reset or rebuilt | 1 | every segment is rebuilt after a restore (decision 5) |
| `gc-heap`, `compact-vertices`, `compact-edges` | 1 | the open after a kill collects; a compaction lost is harmless |
| a count rebuild | 1 | the open's scan |
| the migration record | 1 | a step whose work is in the log is found done and recorded again |
| `set-store-recovery-policy` | 3 | the restore brings the old policy back |
| `replay` of a dump into an open store | 2 | its nodes have no record |
| a peer's Lamport counter | 1 | the replay raises it (decision 11) |
| a hub's conflicts and rejections | not restored | decision 4 |
| a hub's `disclosed/` | not restored | unit 2 |
| a peer's field stamps, node origins, applied ops | 1 | each is in the op's record |
| a device's pull, its cursor and its ack | unit 4 | |
| a shadow swapped in, `compact-device`, `restore-system`, a migration's way back | no checkpoint survives | decision 14 |

- [ ] **Step 2:** Post the table as found on #10120. A row that
  turns out of a kind that loses something unseen stops the unit:
  it goes to Kevin with the row.

### Task 2: The count

**Files:** `store-restore.lisp`, `tests/store-restore-tests.lisp`,
`graph-db.asd`, `store-flush.lisp`, `shadow-store.lisp`,
`runtime-schema.lisp`, `views.lisp`, `txn-log.lisp`.

**Interfaces, produced:**

```lisp
(defun unlogged-count (location &key held))
;; => the count in tx/unlogged, or with HELD in unlogged.dat; 0 for a
;; file that is not there
(defun call-with-unlogged-change (function graph))
(defmacro with-unlogged-change ((graph) &body body))
;; raises tx/'s count, flushed with tx/; BODY past GRAPH's gate;
;; then the held file's, past the gate too
(defun note-unlogged-change-at (location))
;; for a writer that has a location and no graph: both counts, tx/'s
;; first and flushed
(defun settle-unlogged-count (location))
;; the held file's := tx/'s; an open after a kill and a restore
```

- [ ] **Step 1: the failing tests:** `count-starts-at-nothing`;
  `an-unlogged-change-raises-both` (tx/'s is flushed, by
  `with-flushes-recorded`, before the body runs, and the held one
  after); `a-change-that-fails-leaves-tx-ahead` (the body signals:
  tx/'s is one above the held one, which is the safe side);
  `each-counted-change-counts`: `set-store-recovery-policy`,
  `create-vertex-type`, `create-edge-type` and `delete-view` each
  raise it by one, and an `ensure-index`, a `gc-heap` and a commit by
  none; `a-checkpoint-holds-its-count` (the copy's `unlogged.dat` is
  the held one's); `an-open-after-a-kill-settles-the-count`;
  `gate-holds-a-counted-change` (`%sg-held-p`).
- [ ] **Step 2:** run; expected: undefined names.
- [ ] **Step 3:** implement, and call `with-unlogged-change` or
  `note-unlogged-change-at` in the three writers of kind 3.
  `tx/unlogged` is written to a `.tmp`, flushed and renamed, as the
  log's own notes are.
- [ ] **Step 4:** `store-restore-suite`, `store-gate-suite`,
  `checkpoint-suite`, `runtime-schema-suite`, `view-suite`: green.
- [ ] **Step 5:** CHANGELOG; commit.

### Task 3: What an open found, and the checkpoint's check

**Files:** `store-restore.lisp`, `conditions.lisp`, `package.lisp`,
`commit-log.lisp`, `tests/store-restore-tests.lisp`.

**Interfaces, produced:**

```lisp
(defun store-open-finding (location))
;; => :CLEAN, :KILLED, :POWER-LOSS, :LOG-IN-DOUBT or :RESTORING, and
;; as a second value the id in checkpoints/restoring.  STORE-STOP-KIND
;; with the restore's note, which comes first
(defun log-starts-above-at (directory))
;; => what COMMIT-LOG-STARTS-ABOVE would answer for the log in
;; DIRECTORY, which is not open; 0 for none
(defun usable-checkpoint (location))
;; => the id of LOCATION's whole checkpoint when it passes the check
;; and the log reaches it; else NIL and, as a second value, why:
;; :NONE, :DAMAGED, :LOG-STARTS-ABOVE or :UNLOGGED-CHANGE
(defvar *refuse-untrusted-files* nil)
(define-condition no-whole-checkpoint-error (error) ...)
;; location, found, why; restart TRUST-FILES
(define-condition unlogged-change-error (error) ...)
;; location, checkpoint's count, tx/'s; restart RESTORE-ANYWAY
(define-condition store-restored-warning (warning) ...)
;; location, checkpoint id, records replayed
```

- [ ] **Step 1: the failing tests**, each on a store copied while
  open and opened under another boot (`with-cj-boot`):
  `each-finding-is-told` (the five rows, and `restoring` before the
  marker's kind); `log-start-is-read-without-opening` (equal to
  `commit-log-starts-above` of the same log opened, for no log, one
  segment, several, and after a retirement);
  `a-whole-checkpoint-is-usable`;
  `a-damaged-checkpoint-is-not-used` (a file cut short, one of a
  table's four files gone, a mark file that holds another id, a file
  that cannot be opened: each `:damaged`);
  `a-log-that-starts-above-the-checkpoint-refuses`
  (`:log-starts-above`; the log is made to start above by an open
  of the copy with `graph-db::checkpoint-log-floor` swapped for one
  that answers NIL, as an engine before unit 2 would);
  `an-unlogged-change-since-the-checkpoint-is-seen`
  (`:unlogged-change`).
- [ ] **Step 2:** run; expected: undefined names.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** `store-restore-suite`, `commit-log-suite`,
  `store-flush-suite`: green.
- [ ] **Step 5:** commit.

### Task 4: The restore of a store on disk

**Files:** `store-restore.lisp`, `graph.lisp`, `checkpoint.lisp`,
`tests/store-restore-tests.lisp`.

**Interfaces, produced:**

```lisp
(defun restore-from-checkpoint (location id))
;; the design's steps 1 to 4: the note; the held files deleted; the
;; checkpoint's copied in, each flushed, and the directory;
;; tx/log-in-doubt and the note deleted, flushed; the marker of this
;; boot.  => ID.  Called with nothing of the store mapped
(defvar *restore-cut* nil)   ; tests: called with a step's number
```

In `%open-graph-1`, before the marker's test and before anything is
mapped:

1. `store-open-finding`. `:clean` and `:killed`: as now.
2. `:restoring`: without `:recover`,
   `store-not-closed-cleanly-error` whose `found` is `:restoring`;
   with it, `restore-from-checkpoint` from step 2 with the note's id.
3. `:power-loss` or `:log-in-doubt`, with `:recover`, and not a
   device (decision 13): `usable-checkpoint`. An id: the restore,
   then on as the open after a kill, with the marker it wrote as the
   one it found. `:unlogged-change`: `unlogged-change-error`, whose
   restart restores. Else: with `*refuse-untrusted-files*`,
   `no-whole-checkpoint-error`, whose restart goes on as today; without
   it, as today (`files-not-trusted-warning`, or
   `log-behind-data-error` for a log in doubt).
4. After the open's replay: `settle-unlogged-count`, and
   `store-restored-warning` once the store is open.

`checkpoint-graph`'s copy and the restore's share one function for a
tree of held files (`%copy-held-files` takes its source and its
destination).

- [ ] **Step 1: the failing tests.** A helper
  `(%rs-power-loss root copy &key damage)` copies an open store's
  directory, applies DAMAGE to the copy's held files (a function of
  the copy's root: ranges zeroed, a file cut short, a file put back
  from an older copy, a file deleted), and answers the copy; it is
  then opened under another boot. With it:
  - `a-power-loss-is-restored-from`: 200 commits, a checkpoint, 50
    more, a power loss that zeroes a megabyte of `heap.dat` and cuts
    `vertex/table.dat`: the open holds all 250 with their last
    values, and signals `store-restored-warning` with the id and 50.
  - the same for each damage, and with none (files that happen to be
    whole are restored all the same: the open cannot know).
  - `a-log-in-doubt-is-restored-from`: the note is written into the
    copy; after the open it is gone and the store commits.
  - `restore-cut-at-each-step`: `*restore-cut*` leaves after each of
    steps 1 to 4 by `throw`, after a copy of the directory where a
    power loss would come; the copy's next open, and the store's,
    each end with the 250.
  - `restore-again-after-more-commits`;
    `a-restored-store-draws-ids-above-its-log`;
    `a-restore-leaves-the-log-and-the-rest` (`tx/`, `txn-log/`,
    `checkpoints/<id>/` and on a hub `disclosed/` are octet for octet
    as they were; the checkpoint is still whole);
    `a-restored-stores-checkpoint-is-the-same` and the next
    `checkpoint-graph` takes a new one.
  - `without-recover-nothing-is-restored` (the refusal as now, the
    files untouched); `a-killed-store-is-not-restored` (this boot's
    marker: the open after a kill, and `checkpoints/` untouched).
  - `without-a-checkpoint-the-open-goes-on-as-today`, and with
    `*refuse-untrusted-files*` T: `no-whole-checkpoint-error`, the
    files untouched, and `trust-files` goes on.
  - `an-unlogged-change-refuses-the-restore`, and `restore-anyway`.
  - each role: a master, a slave (it asks its master for what is
    above its log, through the stub of
    `tests/commit-feed-tests.lisp`), a hub (its conflicts and
    rejections are as the power loss left them, task 5).
  - `a-device-is-not-restored-yet`.
  - a store with a declared index, a unique slot, a count, a view, a
    spatial slot and a vector slot: after the restore each answers as
    a scan does.
- [ ] **Step 2:** run; expected: each restore test fails (the open
  warns and goes on with damaged files, or signals from them).
- [ ] **Step 3:** implement.
- [ ] **Step 4:** `store-restore-suite`, `checkpoint-suite`,
  `store-flush-suite`, `open-hygiene-suite`, `commit-feed-suite`,
  `recovered-log-suite`, `count-journal-suite`: green.
- [ ] **Step 5:** CHANGELOG; commit.

### Task 5: A peer's counter, a hub's lists, a class the replay adopts

**Files:** `transactions.lisp`, `peer-merge.lisp`,
`peer-streaming.lisp`, `store-flush.lisp`, `schema.lisp`,
`tests/store-restore-tests.lisp`.

- `%replay-record` of a peer's op raises the Lamport counter to the
  op's stamp (`peer-observe-lamport`'s rule, without the gate: an
  open has none to close).
- `conflicts.dat` and `rejections.dat` join `*unheld-names*`;
  `replace-peer-file` flushes its `.tmp` before the rename and the
  directory after, for those two.
- A replayed record of a node whose type the store's schema lacks
  adopts the type first (decision 9).

- [ ] **Step 1: the failing tests:**
  `a-replay-raises-the-lamport-counter` (a hub's copy with
  `lamport.dat` put back from before its last ops: after the open
  the counter is at the last op's stamp, and the next op's is above
  it; on disk and in memory);
  `a-hubs-lists-are-not-in-a-checkpoint`,
  `a-hubs-lists-are-flushed`,
  `a-restored-hub-keeps-its-lists`;
  `a-replay-adopts-a-class-of-another-store` (a node of a class
  declared for store B is committed to store A after A's checkpoint;
  A is restored: the node is there and decodes).
- [ ] **Step 2:** run; expected: each fails.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** `store-restore-suite`, `peer-feed-suite`,
  `peer-recovery-suite`, `peer-conflict-suite`, `store-gate-suite`,
  `checkpoint-suite`, `multi-graph-suite`: green.
- [ ] **Step 5:** CHANGELOG; commit.

### Task 6: A memory graph; a dump's replay; the replacements

**Files:** `memory-graph.lisp`, `store-restore.lisp`, `txn-log.lisp`,
`shadow-store.lisp`, `backup.lisp`, `system-restore.lisp`,
`graph.lisp`, `tests/store-restore-tests.lisp`.

- `open-memory-graph`, before it reads the schema: the finding; for
  `:power-loss` or `:restoring`, and a whole checkpoint that passes
  the check, the files beside the image are replaced from it by the
  restore's steps (the image, `tx/` and the rest of decision 7 stay).
  A memory graph's open never refused an unclean store and does not
  start to.
- `replay` into an open store ends with `checkpoint-graph` (kind 2),
  and returns after it is whole.
- Each whole-store replacement leaves no `checkpoints/`: read
  `swap-in-shadow`, `%replace-store`, `restore-system` and the
  migration's way back; delete the directory where it survives, with
  the store's directory flushed.

- [ ] **Step 1: the failing tests:**
  `a-memory-graphs-other-files-are-restored` (a power loss that cuts
  `schema.dat` and a vector segment: the open holds every commit and
  the segment answers); its twin with the checkpoint's id below the
  image's position; `a-memory-restore-cut-at-each-step`;
  `a-memory-hub-and-a-memory-slave-restore` where the role exists in
  memory; `a-dump-replay-ends-with-a-checkpoint` (and a power loss
  after it restores the replayed nodes);
  `no-replacement-leaves-a-checkpoint` for each of the four.
- [ ] **Step 2:** run; expected: each fails.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** `store-restore-suite`, `memory-graph-suite`,
  `memory-log-suite`, `detach-suite`, `system-restore-suite`,
  `store-migration-suite`, `peer-compact-suite`: green.
- [ ] **Step 5:** CHANGELOG; commit.

### Task 7: The model-based test

**Files:** `tests/restore-model-tests.lisp`,
`tests/restore-model-run.sh`.

- A model is a list of committed values by label, and the list as it
  was at each checkpoint. A run draws from: a commit (create, update,
  delete), `checkpoint-graph`, a clean close and open, a kill (the
  directory copied while open, opened under this boot), a power loss
  (the same under another boot, with a damage drawn from task 4's),
  an unlogged change of each kind, and a cut of a checkpoint or a
  restore at a drawn step. After every open the store holds the
  model's values, and those alone.
- The seed is printed, and a failing run's steps are written to a
  file that `restore-model-run.sh SEED STEPS` plays again.

- [ ] **Step 1:** write the test at 200 steps a backend (disk,
  memory), a fixed list of five seeds and one drawn; and the script
  for a run of any length.
- [ ] **Step 2:** run it; a failure is a finding: a test of its own
  in `store-restore-suite`, the fix, and a line in "Built".
- [ ] **Step 3:** a run of 20,000 steps a backend in `systemd-run`;
  its result in "Built".
- [ ] **Step 4:** commit.

### Task 8: The TLA+ model

**Files:** `docs/tla/Commit.tla`, `docs/tla/README.md`,
`docs/tla/check-commit.sh`.

- `Commit.tla` gets, for a store on disk: a checkpoint (the files and
  the mark as they are with no commit under way), a power loss that
  leaves the files any mix of old and new writes, the restore, and
  the count. The rule stays: after any fault and an open, the store
  holds the commits of the log on the disk, and those alone. A second
  rule: a restore is never made from a checkpoint the log does not
  reach.
- [ ] **Step 1:** write the actions and the two rules; run
  `docs/tla/check-commit.sh` at the sizes `docs/tla/README.md`
  names; a violation is a finding, as in task 7.
- [ ] **Step 2:** a mutation of the model for each rule (a restore
  that skips the count; a floor that ignores the checkpoint) is
  seen to violate it.
- [ ] **Step 3:** the README's table of what is modelled; commit.

### Task 9: The manual, the figures, the handoff

- [ ] **Step 1:** `docs/vivace-graph-v3-doc.org`: Chapter 11's
  "Checkpoints" gets the restore (what an open finds, when it
  restores, what it refuses and the two restarts, what is not
  restored, what counts); Chapter 3's paragraph on the marker and the
  API reference's `open-graph` say what `:if-not-closed :recover` now
  does; the three conditions and the variable in the reference.
  `docs/architecture.md`: `unlogged.dat`, `tx/unlogged` and
  `checkpoints/restoring` in the disk table, the restore among the
  open's steps in the threads figure (the `diagrams` skill; render
  and look). `CLAUDE.md`: the marker's paragraph, the file count, how
  a test makes a power loss with damage. `tests/README.md`: the
  model-based test and its script.
- [ ] **Step 2:** `tests/coverage.sh` on the suites this unit
  touched, `tests/coverage-report.py changed DIR experiment`; each
  line it lists gets a test or a reason.
- [ ] **Step 3:** each fix's test seen to fail with the fix removed:
  each row of task 3's check, each step of task 4, task 5's three,
  task 6's.
- [ ] **Step 4:** the "Built" section of this plan; `Ready for
  review:` on #10120; the handoff, with what was not run (Windows:
  #10127; ECL; CCL; macOS; the whole main suite) and what was not
  measured (the restore's time for a large store, which is unit 5's
  with the rates).
