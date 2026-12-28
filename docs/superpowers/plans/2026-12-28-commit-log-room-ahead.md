# A Commit Log Segment with Its Room Ahead: Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** approved by Kevin on 2026-12-28 and built on
`commit-log-room-10090`. Where the build left the plan (tasks 1 to 3
in one commit, a stopped log's close, the spec's section number, the
reader test), #10090 says how. The numbers below come from a prototype
on the local branch `spike-room-ahead-10090`.

**Goal:** A flush of the commit log carries no change of its file's
length: a segment is given its octets before the appends reach them,
so that `fdatasync` has only the records to write (GH #10090).

**Architecture:** `commit-log.lisp` already writes each record at an
offset it keeps. A segment gains its *room*, the length its file has;
an append that would pass it first writes zeros from there to a
boundary ahead, and then writes its record inside. Nothing is flushed
for the room itself: the next flush of the log carries the zeros and
the new length once, and the flushes after it find no metadata to
commit. A segment that is no longer appended to (rolled, or its log
closed) is cut back to its records, so a closed store's log is what it
is today.

**Tech Stack:** Common Lisp (SBCL; CCL and ECL arms kept), FiveAM,
Bash.

**Spec:** `docs/superpowers/specs/2026-12-24-durable-commit-log-design.md`,
sections 2 and 5 (what a caller relies on; the log's files), and the
measurement on #10090 of 2026-12-28, which this plan adds to the spec
as section 15 in task 5. The steps as they are: `docs/commit-steps.md`.

## What was measured

Commits a second for 1 / 4 / 16 writers, the log as built against the
prototype's zeros ahead, by turns, three rounds (#10090 has the rest):

| | `:flushed`, as built | `:flushed`, zeros ahead | before the log |
|---|---|---|---|
| `linux-xeon-1` | 3,384 / 5,370 / 1,966 | 5,496 / 7,240 / 1,955 | 4,161 / 5,384 / 2,680 |
| `linux-i7-1` | 586 / 1,882 / 5,618 | 1,197 / 4,760 / 4,749 | 5,004 / 6,591 / 5,235 |

A flush of a file that grows took 0.13 ms on `linux-xeon-1` and 1.4 ms
on `linux-i7-1`; of one with its room, 0.03 ms and 0.6 ms.
`posix_fallocate` in place of zeros gave the same median and the slow
twentieth of a file that grows, and fewer commits than zeros on
`linux-xeon-1`. PostgreSQL fills its segments with zeros and RocksDB's
manual says `fallocate` does not spare the metadata.

## Choices for Kevin

1. **Zeros, not `fallocate`.** By the numbers above and by what
   PostgreSQL and RocksDB say of ext4 and XFS.
2. **The appending thread makes the room, and flushes nothing for
   it.** The prototype flushed the room inside the append, under the
   manager's lock (1.5 to 4 ms once a mebibyte). Here the append only
   writes the zeros to the page cache; the commit's own flush, after
   the lock at `:flushed`, carries them. Not a thread that makes room
   ahead of need: it would need a rule for an append that overtakes
   it, for a gain of one slower flush in thousands. What it costs if
   wrong: a commit in about 2,600 waits a few milliseconds longer for
   its flush than the others.
3. **The room doubles from 64 KiB to steps of 1 MiB.** A store's first
   commit writes 64 KiB, not a mebibyte: the test suites make
   thousands of stores, and 1 MiB of zeros took 12 to 160 ms on the
   development machine's disk. The prototype measured 1 MiB steps
   only; the long run is the same.
4. **A segment that is not appended to is exactly its records.** A
   roll and a close cut the room off. An open already cuts the last
   segment at its last whole record, which takes a killed process's
   room with it.
5. **The same code on Windows**, where the room gained and lost
   nothing (#10090, 2026-12-25).
6. **No segment is used again.** PostgreSQL also renames old segments
   into place; here a retired segment is deleted as now.
7. **No change to `docs/tla/Commit.tla`**: no rule of it goes by a
   file's length. `docs/tla/README.md` says so in a line.
8. **A full disk refuses a commit up to a step sooner**, since the
   room is taken early. `check-disk-room`'s limit is far above a step.
9. **The after on the production machine needs Kevin's word again**
   (task 6).

## Global Constraints

- Lisp: spaces only, 80 columns, terse comments that point at #10090.
- `*log-room-first*` and `*log-room-step*` are `defvar`ed in
  `globals.lisp`, beside `*log-segment-size*`.
- A function added to `posix.lisp` needs its twin in `win32.lisp`;
  this plan adds none (`%posix-pwrite-octets`, `%posix-ftruncate` and
  `%posix-file-size-fd` exist on both).
- FiveAM names share the package `graph-db/test`: each new test and
  helper name below was checked against `tests/`.
- No host names in files, issues or commits: `linux-xeon-1`,
  `linux-i7-1`, `linux-xen-1`.
- Each engine commit has the main suite green; each fix's test is
  watched failing with the fix removed.

## Review Focus

1. **A record larger than a step** (a commit of several mebibytes):
   its room must cover it whole. Task 1, `a-record-larger-than-a-step`.
2. **A roll when the room is used up to the octet**: the new segment
   starts with a room of its own and the old one is cut. Task 2,
   `a-rolled-segment-is-its-records`.
3. **A kill between the zeros and the record, or inside a record that
   is followed by room**: the open reads up to the last whole record
   and cuts. Task 2, `a-killed-log-s-room-is-cut-at-the-open` and
   `a-torn-record-before-the-room-is-cut`.
4. **A write of the zeros that fails** (a full disk) while the record
   itself would have fitted: the commit is refused and the log is as
   it was. Task 3, `room-that-cannot-be-made-refuses-the-commit`.
5. **A reader beside the writer** (a master's session, a hub's pull,
   `commit-log-octets-above`): it must stop at the room and not at the
   file's end. Task 4, `a-reader-beside-the-writer-stops-at-the-room`,
   and the feed suites, which run on such logs from task 1 on.

---

### Task 1: A segment has its room

**Files:**
- Modify: `globals.lisp` (beside `*log-segment-size*`)
- Modify: `commit-log.lisp` (`log-segment`, `commit-log-append`,
  `%open-segment`, `%write-segment`)
- Test: `tests/commit-log-tests.lisp`

**Interfaces:**
- Produces: `*log-room-first*` (65,536) and `*log-room-step*`
  (1,048,576); `(log-segment-room segment)`, the octets its file is
  known to hold, never below `log-segment-end`;
  `(%room-wanted end upto) => integer`, pure;
  `(%give-room log segment upto)`, which writes zeros from the room to
  `(%room-wanted end upto)` through `commit-log-fd` and sets the room,
  and lets the write's error through.

- [ ] **Step 1: Write the failing tests**

```lisp
(test the-room-a-segment-takes
  (is (= 65536 (graph-db::%room-wanted 40 500)))
  (is (= 131072 (graph-db::%room-wanted 65526 65836)))
  (is (= 2097152 (graph-db::%room-wanted 1048576 1048976)))
  (is (= 4194304 (graph-db::%room-wanted 3145728 3146000)))
  (is (= 5046272 (graph-db::%room-wanted 40 5000000))))

(test an-append-within-the-room-leaves-the-file-s-length
  (%lg-with-log (log dir)
    (let ((file (first (last (%lg-files dir)))))
      (%lg-append log 1 (%lg-body 30))
      (is (= 65536 (%lg-size file)))
      (loop for id from 2 to 101
            do (%lg-append log id (%lg-body 30)))
      (graph-db::commit-log-flush log)
      (is (= 65536 (%lg-size file)))
      (is (equal (loop for id from 1 to 101 collect id)
                 (%lg-ids log))))))

(test a-record-larger-than-a-step
  (%lg-with-log (log dir)
    (%lg-append log 1 (%lg-body 3000000))
    (%lg-append log 2 (%lg-body 30))
    (is (equal '(1 2) (%lg-ids log)))
    (is (zerop (mod (%lg-size (first (last (%lg-files dir))))
                    65536)))))
```

- [ ] **Step 2: Run them to see them fail**

Run: `tests/run-suite.sh commit-log-suite`
Expected: the three fail; the first with `%room-wanted` undefined, the
second with a size of 91 where 65,536 is wanted.

- [ ] **Step 3: Implement**

`%room-wanted`: `(max upto (min (* 2 end) (+ end *log-room-step*)))`
rounded up to a multiple of `*log-room-first*`.
`commit-log-append` calls `%give-room` when its record would end past
the room, inside the `handler-case` that already answers a failed
write with `%undo-append`. `%open-segment` sets the room to the file's
size; `%write-segment` to what it wrote.

- [ ] **Step 4: Run the suite**

Run: `tests/run-suite.sh commit-log-suite`
Expected: every test passes but
`a-full-disk-refuses-and-leaves-the-log-as-it-was`, which task 3
answers. Then `commit-durability-suite`, `commit-feed-suite` and
`peer-feed-suite`: all pass.

- [ ] **Step 5: Commit**

```bash
git add globals.lisp commit-log.lisp tests/commit-log-tests.lisp
git commit -m "A commit log segment takes its room ahead (#10090)"
```

### Task 2: A segment that is not appended to is its records

**Files:**
- Modify: `commit-log.lisp` (`%roll-segment`, `close-commit-log`,
  `%close-segment`)
- Test: `tests/commit-log-tests.lisp`

**Interfaces:**
- Consumes: `log-segment-room`.
- Produces: `(%cut-room log)`: cuts the last segment's file to
  `log-segment-end` and sets its room; a cut that fails is logged at
  warning level and leaves the room, since no reader goes by it.

- [ ] **Step 1: Write the failing tests**

```lisp
(test a-closed-log-is-its-records
  (%lg-with-directory (dir)
    (let ((log (graph-db::open-commit-log dir)))
      (dolist (id '(1 2 3)) (%lg-append log id (%lg-body 30)))
      (let ((end (graph-db::log-segment-end
                  (first (last (graph-db::commit-log-segments log))))))
        (graph-db::close-commit-log log)
        (is (= end (%lg-size (first (last (%lg-files dir))))))))
    (is (= 3 (length (%lg-read dir))))))

(test a-rolled-segment-is-its-records
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%lg-with-log (log dir)
      (loop for id from 1 to 8
            do (%lg-append log id (%lg-body 60)))
      (let ((files (%lg-files dir)))
        (is (< 1 (length files)))
        (is (> 65536 (%lg-size (first files))))
        (is (= 65536 (%lg-size (first (last files)))))
        (is (equal '(1 2 3 4 5 6 7 8) (%lg-ids log)))))))

(test a-killed-log-s-room-is-cut-at-the-open
  (%lg-with-log (log dir)
    (dolist (id '(1 2 3)) (%lg-append log id (%lg-body 30)))
    (graph-db::commit-log-flush log)
    (let* ((copy (%lg-copy dir))
           (file (first (last (%lg-files copy)))))
      (is (= 65536 (%lg-size file)))
      (is (= 3 (length (%lg-read copy))))
      (is (> 65536 (%lg-size file))))))

(test a-torn-record-before-the-room-is-cut
  (%lg-with-log (log dir)
    (dolist (id '(1 2 3)) (%lg-append log id (%lg-body 30)))
    (graph-db::commit-log-flush log)
    (let* ((copy (%lg-copy dir))
           (file (first (last (%lg-files copy))))
           (octets (%rl-octets file))
           (third (- (graph-db::log-segment-end
                      (first (last (graph-db::commit-log-segments log))))
                     5)))
      (setf (aref octets third) (logxor 1 (aref octets third)))
      (%lg-write octets file)
      (is (equal '(1 2) (mapcar #'car (%lg-read copy)))))))
```

- [ ] **Step 2: Run them to see them fail**

Run: `tests/run-suite.sh commit-log-suite`
Expected: the first two fail on a size of 65,536; the last two pass
already (the open's cut is there), and stay as the twins of the fix.

- [ ] **Step 3: Implement** `%cut-room`; `close-commit-log` calls it
after its flush and before `%close-segment`; `%roll-segment` calls it
for the old segment under the hold in which it adopts the new one.

- [ ] **Step 4: Run** `commit-log-suite`: all but task 3's test pass.

- [ ] **Step 5: Commit**

```bash
git add commit-log.lisp tests/commit-log-tests.lisp
git commit -m "A rolled or closed segment is cut to its records (#10090)"
```

### Task 3: Room that cannot be made

**Files:**
- Modify: `commit-log.lisp` (`%undo-append`)
- Modify: `tests/commit-log-tests.lisp`
  (`a-full-disk-refuses-and-leaves-the-log-as-it-was`)

**Interfaces:**
- Consumes: `%give-room`, `%undo-append`.
- Produces: `%undo-append` sets the segment's room to the offset it
  cut to.

- [ ] **Step 1: Write the failing test, and correct one**

```lisp
(test room-that-cannot-be-made-refuses-the-commit
  (%lg-with-log (log dir)
    (%tl-with ((graph-db::*log-room-first* 1024))
      (let ((file (first (last (%lg-files dir)))))
        (%lg-append log 1 (%lg-body 30))
        (is (= 1024 (%lg-size file)))
        (let ((position (graph-db::commit-log-position log)))
          (%lg-call-with-writes
           (%lg-failing-write :whole)
           (lambda ()
             (signals graph-db:log-append-error
               (%lg-append log 2 (%lg-body 2000)))))
          (is (= position (graph-db::commit-log-position log)))
          (is (null (graph-db::commit-log-stopped-p log))))
        ;; The cut took the room: the next append makes it again.
        (%lg-append log 2 (%lg-body 30))
        (is (= 1024 (%lg-size file)))
        (is (equal '(1 2) (%lg-ids log)))))))
```

In `a-full-disk-refuses-and-leaves-the-log-as-it-was`, the file's size
after the refusal is the end of its records, not its size before
(the cut takes the room): replace `(is (= size (%lg-size file)))`
with `(is (= end (%lg-size file)))`, `end` being the last segment's
`log-segment-end` read before the failing append. The other
assertions stay.

- [ ] **Step 2: Run** `tests/run-suite.sh commit-log-suite`.
Expected: the new test fails on the size after its last append, 142
for 1,024: the record went past a file that the cut had shortened,
which grows it at each append again. The corrected one passes.

- [ ] **Step 3: Implement** the room's reset in `%undo-append`.

- [ ] **Step 4: Run** `commit-log-suite` and
`commit-durability-suite`: all pass.

- [ ] **Step 5: Commit**

```bash
git add commit-log.lisp tests/commit-log-tests.lisp
git commit -m "Room that cannot be made refuses the commit (#10090)"
```

### Task 4: A reader beside the writer, every role, and a kill

**Files:**
- Test: `tests/commit-log-tests.lisp`
- Run: `tests/commit-kill.sh`, `tests/replication-runs.sh`

**Interfaces:**
- Consumes: `map-commit-log`, `commit-log-octets-above` as they are.

- [ ] **Step 1: Write the test**

```lisp
(test a-reader-beside-the-writer-stops-at-the-room
  (%lg-with-log (log dir)
    (dolist (id '(1 2 3)) (%lg-append log id (%lg-body 30)))
    (let* ((segment (first (last (graph-db::commit-log-segments log))))
           (place (graph-db::map-commit-log
                   (lambda (id kind body)
                     (declare (ignore id kind body)))
                   log)))
      (is (equal (cons (graph-db::log-segment-id segment)
                       (graph-db::log-segment-end segment))
                 place))
      (is (= (- (graph-db::log-segment-end segment)
                graph-db::+log-header-size+)
             (+ (graph-db::commit-log-octets-above log 0)
                (* 3 graph-db::+log-record-head+)))))))
```

- [ ] **Step 2: Run it.** Expected: it passes, by `%scan-segment`'s
check of a record's length. Then prove it can fail: with that check
(`(<= 13 length)`) removed the test errors on a record of no length;
restore it.

- [ ] **Step 3: The kill tests**, each role at `:flushed` and
`:strict`, as unit 3 ran them:
`CK_ROLE=plain|master|slave|hub|device tests/commit-kill.sh`.
Expected: every round ends as wanted, as at 180c5b6.

- [ ] **Step 4:** `tests/replication-runs.sh here`: 95 checks pass.
The main suite: `tests/run-system-tests.sh graph-db`, no failure.

- [ ] **Step 5: Commit**

```bash
git add tests/commit-log-tests.lisp
git commit -m "tests: a reader stops at a segment's room (#10090)"
```

### Task 5: The record

**Files:**
- Modify: `docs/superpowers/specs/2026-12-24-durable-commit-log-design.md`
  (a section 15, "Room ahead": the measurement, choices 1 to 8)
- Modify: `docs/commit-steps.md` (the append's step)
- Modify: `docs/vivace-graph-v3-doc.org` (Chapter 5, the log's files)
- Modify: `docs/architecture.md` (the "On disk" table's row for
  `tx/log-*.vgl`: longer than its records while it is appended to)
- Modify: `docs/tla/README.md` (one line: no rule goes by a length)
- Modify: `CHANGELOG.md` (Changed)
- Modify: `tests/windows-suites.txt` if a suite was added (none is)

- [ ] **Step 1:** write them. No figure changes: the table is text.
- [ ] **Step 2:** `git ls-files | xargs grep -l "$(hostname -s)"`
prints nothing.
- [ ] **Step 3: Commit** `docs: a segment's room ahead (#10090)`.

### Task 6: The after

- [ ] **Step 1:** `bench-commit-writers` at `:flushed` and `:strict`,
1, 4 and 16 writers, experiment as it is against this branch, by
turns, three rounds, with the script of the prototype's run
(`spike/run-choices.sh`, two trees in place of a variable), on
`linux-i7-1` and `linux-xen-1`, and on `linux-xeon-1` on Kevin's word.
Expected: within the rounds' spread of the prototype's numbers above.
- [ ] **Step 2:** the main suite's wall time on `linux-xen-1`, before
and after, once each: the room must not make the suites slower
(choice 3). Expected: within 5%.
- [ ] **Step 3:** an entry in `docs/perf-baselines.md`; commit.
- [ ] **Step 4:** `tests/coverage.sh`, then
`tests/coverage-report.py changed DIR experiment`: each line it lists
gets a test or a reason.
- [ ] **Step 5:** the Windows session runs `commit-log-suite`,
`commit-durability-suite`, `commit-feed-suite` and `peer-feed-suite`
there (`tests/windows.sh`), before the push.
