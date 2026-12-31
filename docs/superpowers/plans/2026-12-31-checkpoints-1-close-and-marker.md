# A Close That Is Whole on the Disk, and a Marker That Knows Its Boot: Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** A store without a `.dirty` marker is whole on the disk, an
open tells a killed process from a machine that went down, and the
system directory's writes are flushed (#10118, unit 1 of the
checkpoint design, #10082; tracker #10085).

**Architecture:** One new file, `store-flush.lisp`, knows which names
of a store's directory a checkpoint holds, flushes them by walking the
directory, and reads and writes the marker. A close calls the walk
before it takes the marker away. An open and a make write the marker,
flushed, before their first write. The marker holds the boot's
identity, and `store-stop-kind` reads it. No checkpoint and no restore
yet: under `:if-not-closed :recover` an open that sees a power loss
warns and goes on as today.

**Tech Stack:** Common Lisp (SBCL first; `#+ccl`, `#+ecl` arms kept),
FiveAM, the flush primitives that exist (`%posix-fsync-file`,
`%posix-fsync-directory`, on POSIX and Windows).

**Spec:** `docs/superpowers/specs/2026-12-31-checkpoints-design.md`,
sections 0, 6, 9, and 16 (points 1 to 5). The facts this plan argues
from are in `docs/superpowers/notes/2026-12-31-checkpoints-audits.md`,
Part 2.

**Status:** approved by Kevin, 2026-12-31 ("build it"); built in the
session (superpowers:executing-plans) on the branch
`checkpoints-1-10118`, tasks 1 to 8, then one review of the whole
branch by a fresh reviewer. What that found, and what was decided on
the way, is at the end of this plan.

**The units after this one** each get a plan of their own, as the
commit log's did: #10119 (the gate and the checkpoint), #10120 (the
restore and the count), #10121 (a device, after a decision of
Kevin's), #10122 (the store's own checkpoints, the refusal, the rates,
the manual).

## Global Constraints

- Lisp: spaces only, 80 columns, terse comments that point to the
  spec or the issue.
- No host names in any file, commit message or issue text: "the
  development host", "the production host".
- Never weaken a test. Each new test is seen to fail with its fix
  removed before it is trusted.
- Run the suites a task names, with `tests/run-suite.sh SUITE`, never
  the whole main suite by hand. A run under ten minutes in the
  foreground; a longer one in `systemd-run --user`.
- `linear-hash.lisp` is not touched.
- `posix.lisp` and `win32.lisp` change together: a `declaim` or a
  function added to one goes into the other under the same name.
- Windows and ECL are not run in this unit; the handoff says so.
- One commit per task, with the session's attribution lines. Docs
  travel with the code: the CHANGELOG entry is written in the task
  that changes behaviour, the manual in task 8.
- Nothing is merged or pushed without Kevin's word.

## What this unit decides (mine, for Kevin to see)

1. **The marker's content:** two lines, the universal time and the
   boot's identity, each printed with `~S`. A marker with no second
   line is an older engine's (or one cut before it was flushed, which
   comes before any write): it reads as a killed process (choice 11).
2. **The kinds:** `store-stop-kind` answers `:clean`, `:killed`,
   `:power-loss` or `:log-in-doubt`. `:power-loss` is a marker whose
   identity is not this boot's, or `NIL` on either side.
3. **`:recover` goes on, with a warning** (`files-not-trusted-warning`)
   until unit 5 switches the refusal on (spec 16, point 4).
4. **The close walks the directory.** It flushes every file outside
   `tx/`, `txn-log/`, `checkpoints/` and `.dirty`, then each
   directory, deepest first.
5. **A flush that fails at a close keeps the marker** and signals
   `close-lost-writes-error`, as a failed `msync` does now.
6. **A flush that fails in the system directory signals**, and the id
   or the line it guarded is not used. The schema manifest keeps its
   contract and answers NIL.
7. **A dump is flushed** before its rename (spec 16, point 3).
8. **No switch turns the flushes off.** If task 8's numbers show a
   suite more than a tenth slower, that goes to Kevin with the
   numbers; a test-only switch is not built on a guess.

## Review Focus

Inputs the spec implies and a person will meet, each pinned by a test
in the task named:

1. A marker that is empty, or holds bytes the reader cannot read: the
   open must answer `:killed`, never a reader error (task 3).
2. A machine with no boot identity (`boot-identity` answers NIL): an
   unclean store there always reads as `:power-loss`, and `:recover`
   must still open it (task 6).
3. A flush that fails while a store closes: the marker stays, the
   close says which store, and the next open sees a store that was
   not closed (task 5).
4. A file that goes away, or a link to a directory, inside the store
   while the walk runs: the walk neither signals for the first nor
   follows the second (task 2).
5. A flush that fails while the clock raises its ceiling: no id above
   the old ceiling is issued (task 7).

---

### Task 1: The numbers before

**Files:**
- Create: `tests/perf/close-flush-bench.lisp`, `tests/perf/close-flush-bench.sh`

**Interfaces:**
- Produces: `tests/perf/close-flush-bench.sh CHECKOUT` prints three
  lines, each `name seconds`: `open-close` (the mean of 20 opens and
  closes of a clean store of 40,000 vertices with one view and one
  `def-index`, `:snapshot-p nil`), `close-after-writes` (the close
  after 2,000 one-vertex commits), `commits` (12,288 one-vertex
  commits at `:durability :relaxed`, so that three blocks of the
  clock are crossed and the log's flush is out of the figure).

- [ ] **Step 1:** Write the two files on the pattern of
  `tests/perf/log-open-rate.lisp` and its use of `tests/env.sh`
  (`source_registry CHECKOUT`), with the store under
  `~/.cache/vg-close-bench/` in a fresh `mktemp -d`, deleted at the
  end by its literal path.
- [ ] **Step 2:** Run it three times on the development host and note
  the load. Post the lines on #10118 as "before, at <commit>".
- [ ] **Step 3:** Commit (`[skip-docs]`: a bench script).

### Task 2: The walk and the flush

**Files:**
- Create: `store-flush.lisp`; add `(:file "store-flush" :depends-on
  ("utilities"))` to `graph-db.asd` after `"utilities"`
- Modify: `posix.lisp:163`, `win32.lisp:502-509`
  (`(declaim (notinline %posix-fsync-directory))`, and
  `%posix-fsync-file` in `win32.lisp` if it lacks it)
- Create: `tests/store-flush-tests.lisp` (suite `store-flush-suite`,
  `:in graph-db-suite`); add it to `graph-db.asd` after
  `"open-hygiene-tests"`, so that the macros and helpers it borrows
  are loaded first (`with-cj-boot`, `%oh-leave-marker`, `%ml-crash`,
  `pv-open`). Grep `tests/` for each new test and helper name before
  using it: the suite's files share one package

**Interfaces:**
- Produces:
  - `(defparameter *unheld-names* '("tx" "txn-log" "checkpoints"
    ".dirty"))`: the names at the top of a store's directory that a
    checkpoint does not hold.
  - `(%held-files location)` => `(values files directories)`, lists
    of namestrings. FILES: every name under LOCATION that is not a
    directory, at any depth, outside the unheld names. DIRECTORIES:
    each subdirectory walked, deepest first, then LOCATION last. Names
    come from `%posix-directory-names`. A name for which
    `%posix-readlink` answers is listed as a file and not descended
    into.
  - `(flush-store-files location)` => the number of files flushed.
    `%posix-fsync-file` on each of FILES, then
    `%posix-fsync-directory` on each of DIRECTORIES. A file that no
    longer exists when its turn comes is passed over; any other error
    goes on to the caller.
  - `(%flush-written path &key new-p)`: `%posix-fsync-file` on PATH,
    and with NEW-P `%posix-fsync-directory` on its directory.
  - In the tests: `(with-flushes-recorded (var) &body body)`, which
    swaps both primitives for ones that push `(:file PATH)` or
    `(:directory PATH)` onto VAR, newest first, and then call the
    original; and `(with-failing-flush (substring) &body body)`,
    whose swap signals `error` for a path that holds SUBSTRING.

- [ ] **Step 1: Write the failing tests** in `store-flush-suite`:

```lisp
(test the-walk-holds-all-but-the-unheld-names
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (dolist (f '("heap.dat" ".dirty" "vertex/table.dat"
                   "applied-ops/config.dat" "tx/log-1.vgl"
                   "txn-log/snap-1" "checkpoints/0001/heap.dat"
                   "deep/tx/kept.dat"))
        (%sf-touch root f))
      (multiple-value-bind (files directories)
          (graph-db::%held-files root)
        (is (equal '("applied-ops/config.dat" "deep/tx/kept.dat"
                     "heap.dat" "vertex/table.dat")
                   (%sf-relative root files)))
        (is (equal root (car (last directories))))
        (is (< (position "deep/tx/" (%sf-relative root directories)
                         :test #'equal)
               (position "deep/" (%sf-relative root directories)
                         :test #'equal)))))))

(test the-flush-reaches-every-held-file-then-every-directory
  ;; with-flushes-recorded: 4 (:file ...) events, all before the
  ;; first (:directory ...) event; the last event is (:directory root)
  ...)

(test the-walk-passes-a-file-that-went-away
  ;; swap %posix-fsync-file to delete "heap.dat" and signal when it
  ;; is asked for it: flush-store-files returns 3 and does not signal
  ...)

(test the-walk-does-not-follow-a-link-to-a-directory
  ;; a symbolic link "loop" -> root: %held-files lists "loop" among
  ;; the files and terminates (POSIX only: #-win32)
  ...)

(test a-flush-error-goes-on-to-the-caller
  (signals error
    (with-failing-flush ("vertex") (graph-db::flush-store-files root))))
```

- [ ] **Step 2:** `tests/run-suite.sh store-flush-suite`. Expected:
  the build fails or every test errors on undefined functions.
- [ ] **Step 3:** Implement the four definitions and the two
  `declaim`s.
- [ ] **Step 4:** Run the suite again: all pass. Then
  `tests/check-build-warnings.sh`: no new warning.
- [ ] **Step 5:** Commit (`[skip-docs]`: no behaviour changes yet).

### Task 3: The marker and its kinds

**Files:**
- Modify: `store-flush.lisp`, `package.lisp` (export
  `store-stop-kind`), `memory-graph.lisp:211-214`
- Test: `tests/store-flush-tests.lisp`

**Interfaces:**
- Consumes: `%flush-written`; `boot-identity` (`posix.lisp:627`,
  `win32.lisp:764`); `*log-in-doubt-name*`.
- Produces:
  - `(%write-marker location)` => the marker's namestring. Writes
    `LOCATION/.dirty` (`:if-exists :supersede`) as
    `(format out "~S~%~S~%" (get-universal-time) (boot-identity))`
    under `with-standard-io-syntax`, then flushes the file and
    LOCATION.
  - `(%read-marker location)` => `(values present-p identity
    identity-line-p)`. Never signals: what it cannot read counts as a
    line that is not there.
  - `(store-stop-kind location)`, exported:

    | It finds | Answer |
    |---|---|
    | `tx/log-in-doubt` | `:log-in-doubt` |
    | no marker | `:clean` |
    | a marker with no identity line | `:killed` |
    | an identity line that is a string `equal` to `(boot-identity)` | `:killed` |
    | any other identity line, or `(boot-identity)` is NIL | `:power-loss` |

  - `%write-dirty-marker` in `memory-graph.lisp` becomes a call of
    `%write-marker`.

- [ ] **Step 1: Write the failing tests:**

```lisp
(test a-marker-of-this-boot-reads-as-a-kill
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (is (eq :clean (graph-db:store-stop-kind root)))
      (with-cj-boot ("boot-a")
        (graph-db::%write-marker root)
        (is (eq :killed (graph-db:store-stop-kind root))))
      (with-cj-boot ("boot-b")
        (is (eq :power-loss (graph-db:store-stop-kind root)))))))

(test a-machine-without-an-identity-reads-as-a-power-loss
  ;; written under (with-cj-boot (nil)), read under "boot-a";
  ;; and written under "boot-a", read under nil: :power-loss twice
  ...)

(test an-older-engine-s-marker-reads-as-a-kill
  ;; the file holds "3976128000" alone (%oh-leave-marker): :killed
  ...)

(test a-marker-that-cannot-be-read-reads-as-a-kill
  ;; three files: empty; "#<"; 4 KiB of #xFF octets.  Each :killed,
  ;; none signals
  ...)

(test a-log-in-doubt-comes-before-the-marker
  ;; tx/log-in-doubt and no marker: :log-in-doubt
  ...)

(test the-marker-is-flushed-with-its-directory
  ;; with-flushes-recorded: (:file ".../.dirty") then
  ;; (:directory root), in that order
  ...)
```

  `with-cj-boot` is `tests/count-journal-tests.lisp:25`.
- [ ] **Step 2:** Run `store-flush-suite`: the six fail.
- [ ] **Step 3:** Implement.
- [ ] **Step 4:** Run `store-flush-suite`, `open-hygiene-suite`,
  `memory-graph-suite`: all pass.
- [ ] **Step 5:** Commit, with the CHANGELOG line for
  `store-stop-kind`.

### Task 4: The marker comes first

**Files:**
- Modify: `graph.lisp` (`%gos` structure at 427; `%abort-graph-open`
  at 490-529; `%make-graph-1` at 548 and 645-646; `%open-graph-1` at
  1004-1016 and 1173-1175), `memory-graph.lisp` (346-347, 1269-1270,
  `%abort-memory-graph-open` at 259)
- Test: `tests/store-flush-tests.lisp`

**Interfaces:**
- Consumes: `%write-marker`, `flush-store-files`.
- Produces: the state structure gets a slot `marker`: the namestring
  of a marker this open or make wrote where none was, else NIL.
  - `%open-graph-1`: with no marker found, `(setf (%gos-marker state)
    (%write-marker location))` right after the two refusals
    (1004-1014), before `"Opening graph."`. With one found under
    `:recover`, the old place (1173) writes it:
    `(when (%gos-inherited-marker state) (%write-marker location))`.
  - `%make-graph-1`: the same `setf` right after
    `ensure-directories-exist` (548); the write at 645-646 goes.
  - `%abort-graph-open`: the marker's deletion leaves the
    `(when graph ...)` form. When `(%gos-marker state)` is set and
    neither `mutated` nor `inherited-marker`: `flush-store-files`,
    then `%delete-file` of the marker, then
    `%posix-fsync-directory`, in one `ignore-errors`, so that a flush
    that fails leaves the marker.
  - `make-memory-graph` and `open-memory-graph`: the marker's write
    moves above `update-schema`. `%abort-memory-graph-open` flushes
    the directory after it deletes a marker.

- [ ] **Step 1: Write the failing tests.** Each records the flushes
  and reads the store's directory at the moment the marker's file is
  flushed (the recording swap calls a hook for `.dirty`):

```lisp
(test a-make-writes-its-marker-before-any-other-file
  ;; at the marker's flush the directory holds .dirty alone
  ...)

(test an-open-writes-its-marker-before-it-rewrites-the-schema
  ;; at the marker's flush schema.dat's write date and length are
  ;; what the clean close left
  ...)

(test a-memory-make-and-open-write-the-marker-first
  ;; the same two, with make-memory-graph and open-memory-graph
  ...)

(test a-recovering-open-keeps-the-marker-it-found-until-it-recovers
  ;; an older engine's marker (%oh-leave-marker), :if-not-closed
  ;; :recover: the file is unchanged when schema.dat is rewritten,
  ;; and holds this boot's identity once the open returns
  ...)

(test an-aborted-open-flushes-before-it-deletes-its-marker
  ;; as aborted-open-graph-early-registration-deletes-dirty
  ;; (tests/open-hygiene-tests.lisp:236): the recorded events hold
  ;; (:file ".../schema.dat") before the marker is gone, and
  ;; (:directory root) last
  ...)

(test an-aborted-open-whose-flush-fails-keeps-its-marker
  ;; the same abort under (with-failing-flush ("schema.dat")):
  ;; .dirty is still there
  ...)

(test an-open-refused-before-its-graph-exists-leaves-no-marker
  ;; heap.dat's first octet set to 0, so open-memory refuses: no
  ;; .dirty afterwards (the deletion no longer needs the graph)
  ...)
```

- [ ] **Step 2:** Run `store-flush-suite`: the seven fail.
- [ ] **Step 3:** Implement.
- [ ] **Step 4:** Run `store-flush-suite`, `open-hygiene-suite`,
  `memory-graph-suite`, `memory-log-suite`, `store-files-suite`,
  `type-id-width-suite` (it fingerprints a store's files across an
  open, #543): all pass.
- [ ] **Step 5:** Commit, with the CHANGELOG line.

### Task 5: The close flushes, and so does a dump

**Files:**
- Modify: `graph.lisp:1660-1686` (`close-graph :around`),
  `txn-log.lisp:57-92` (`snapshot`)
- Test: `tests/store-flush-tests.lisp`

**Interfaces:**
- Consumes: `flush-store-files`, `*unflushed-files*`,
  `%settle-dirty-marker`.
- Produces:
  - `close-graph :around`: after `call-next-method` and before
    `%settle-dirty-marker`, `(flush-store-files (location graph))`
    in a `handler-case` whose `error` clause pushes the location
    onto `*unflushed-files*`. After a marker was deleted,
    `(ignore-errors (%posix-fsync-directory (location graph)))`.
  - `snapshot`: `%posix-fsync-file` on the file in
    `txn-log/in-progress/` after its stream is closed and before the
    rename; `%posix-fsync-directory` on `txn-log/` after it.

- [ ] **Step 1: Write the failing tests.** A helper
  `(%sf-close-events thunk)` runs a close under the recording swap
  with `%delete-file` swapped too, and returns the events in order
  with `(:delete PATH)` among them:

```lisp
(test a-clean-close-flushes-every-held-file-before-the-marker-goes
  ;; a store with a view, a def-index, a :unique slot, a count
  ;; declaration, a spatial index and a vector segment, after ten
  ;; commits.  For the events E of its close and the files F that
  ;; %held-files lists once it is closed:
  ;;  - every member of F has a (:file ...) event
  ;;  - each of those comes before (:delete ".../.dirty")
  ;;  - (:directory root) comes once before the delete and once
  ;;    after it
  ...)

(test a-hub-s-and-a-device-s-close-flush-their-peer-files
  ;; pv-open's roles (tests/peer-vector-tests.lisp:39): lamport.dat,
  ;; field-stamps.dat and applied-ops/table.dat are among the
  ;; flushed, after one own commit each
  ...)

(test a-memory-graph-s-close-flushes-its-other-files
  ;; schema.dat and a vseg file are among the flushed, and
  ;; graph.img too
  ...)

(test a-close-whose-flush-fails-keeps-the-marker-and-says-so
  (signals graph-db:close-lost-writes-error
    (with-failing-flush ("views.dat") (close-graph g :snapshot-p nil)))
  ;; then: .dirty exists; store-stop-kind is :killed; an open with
  ;; :if-not-closed :recover returns the ten vertices
  ...)

(test a-dump-is-flushed-before-it-is-renamed
  ;; (snapshot g) under the recorder with %rename-file swapped:
  ;; (:file ".../txn-log/in-progress/...") before the rename, and
  ;; (:directory ".../txn-log/") after it
  ...)
```

- [ ] **Step 2:** Run `store-flush-suite`: the five fail.
- [ ] **Step 3:** Implement.
- [ ] **Step 4:** Run `store-flush-suite`, `open-hygiene-suite`,
  `memory-graph-suite`, `memory-log-suite`, `detach-suite`,
  `peer-recovery-suite`, `recovered-log-suite`: all pass.
- [ ] **Step 5:** Commit, with the CHANGELOG line.

### Task 6: The open says what it found

**Files:**
- Modify: `conditions.lisp:99-112`, `package.lisp`,
  `graph.lisp:1007-1014`, `memory-graph.lisp:1414`
- Test: `tests/store-flush-tests.lisp`

**Interfaces:**
- Consumes: `store-stop-kind`.
- Produces:
  - `store-not-closed-cleanly-error` gets a slot `found` (`:initarg
    :found`, reader `store-not-closed-found`, exported, default
    `:killed`). For `:power-loss` its report says that the machine
    went down while the store was open, that its files may be torn,
    that deleting the marker would vouch for them, and that
    `:if-not-closed :recover` goes on with them as they are. For
    `:killed` the report is today's.
  - `files-not-trusted-warning` (a `warning`; readers
    `files-not-trusted-location`, `files-not-trusted-found`; all
    exported), signalled with `warn` by `%open-graph-1` and by
    `open-memory-graph` when a marker is found, the kind is
    `:power-loss`, and the open goes on.
  - `%open-graph-1` reads the kind once, where it finds the marker,
    and hands it to the error or the warning.

- [ ] **Step 1: Write the failing tests:**

```lisp
(test an-open-after-a-power-loss-refuses-and-says-so
  ;; a store left open under (with-cj-boot ("boot-a")), its
  ;; directory copied with %copy-directory-tree, the copy opened
  ;; under (with-cj-boot ("boot-b")) with no :if-not-closed:
  ;; store-not-closed-cleanly-error whose store-not-closed-found is
  ;; :power-loss and whose report holds "machine went down" and
  ;; does not hold "delete"
  ...)

(test a-recovering-open-after-a-power-loss-warns-and-goes-on
  ;; the same copy with :if-not-closed :recover: one
  ;; files-not-trusted-warning with found :power-loss; the open
  ;; returns what was committed; the close leaves no marker
  ...)

(test a-recovering-open-after-a-kill-does-not-warn
  ;; opened under "boot-a": no files-not-trusted-warning
  ...)

(test a-machine-without-an-identity-still-opens-under-recover
  ;; written and read under (with-cj-boot (nil)): the warning, and
  ;; the open returns
  ...)

(test a-memory-graph-s-open-after-a-power-loss-warns
  ;; %ml-crash's copy (tests/memory-log-tests.lisp:48) read under
  ;; another boot: the warning, and the open returns
  ...)

(test a-refusal-after-a-kill-reads-as-before
  ;; found is :killed, and the report is the one
  ;; open-graph-dirty-refusal-is-named-with-location checks
  ...)
```

- [ ] **Step 2:** Run `store-flush-suite`: the six fail.
- [ ] **Step 3:** Implement.
- [ ] **Step 4:** Run `store-flush-suite`, `open-hygiene-suite`,
  `memory-graph-suite`, `memory-log-suite`, `count-journal-suite`,
  `peer-recovery-suite`, `recovered-log-suite`: all pass.
- [ ] **Step 5:** Commit, with the CHANGELOG line.

### Task 7: The system directory

**Files:**
- Modify: `system-clock.lisp` (`%write-clock-ceiling` 45-60,
  `journal-append` 128-160, `%journal-truncate-to` 210-238),
  `type-registry.lisp:179-188`, `store-registry.lisp:142-154`,
  `runtime-schema.lisp:36-55`, `system-restore.lisp:615-627`
- Test: `tests/store-flush-tests.lisp`

**Interfaces:**
- Consumes: `%flush-written`.
- Produces: each writer calls `(%flush-written file :new-p new)`
  once its stream is closed or its output finished, where NEW is
  whether the file was absent before the write. In
  `%journal-truncate-to` the temporary file is flushed before the
  rename and the directory after it. In `%write-clock-ceiling` the
  flush comes before `(setf (system-clock-ceiling clock) value)`. In
  `%write-schema-manifest-record` it is inside the `handler-case`
  that answers NIL. `edge-occupancy.dat` stays as it is.

- [ ] **Step 1: Write the failing tests:**

```lisp
(test the-clock-s-ceiling-is-flushed-before-it-is-used
  ;; under the recorder, draw ids until the ceiling moves: a
  ;; (:file ".../system-clock.dat") event comes with each move
  ...)

(test a-ceiling-that-cannot-be-flushed-issues-no-id
  ;; under (with-failing-flush ("system-clock.dat")), drawing past
  ;; the ceiling signals; the clock's ceiling is unchanged; after
  ;; the swap is lifted the next id is above every id issued before
  ...)

(test a-new-type-s-registry-line-is-flushed
  ;; registry-intern of a fresh symbol: (:file ".../type-registry.log")
  ...)

(test a-new-store-s-registry-line-is-flushed
  ;; store-registry-intern of a fresh name:
  ;; (:file ".../store-registry.log")
  ...)

(test a-registry-line-that-cannot-be-flushed-is-not-handed-out
  ;; under with-failing-flush, store-registry-intern signals, and
  ;; the name is not in store-registry-names
  ...)

(test the-clock-s-journal-is-flushed-at-each-line
  ;; an open with a clock: (:file ".../system-journal.log")
  ...)

(test the-schema-manifest-is-flushed-or-answers-nil
  ;; a row written: (:file ".../schema-manifest.dat"); under
  ;; with-failing-flush %write-schema-manifest-record answers NIL
  ...)

(test a-file-made-in-the-system-directory-flushes-the-directory
  ;; in an empty system directory the first registry line gives
  ;; (:directory <system directory>) as well
  ...)
```

- [ ] **Step 2:** Run `store-flush-suite`: the eight fail.
- [ ] **Step 3:** Implement.
- [ ] **Step 4:** Run `store-flush-suite`, `system-clock-suite`,
  `type-registry-suite`, `store-registry-suite`,
  `runtime-schema-suite`, `detach-suite`: all pass.
- [ ] **Step 5:** Commit, with the CHANGELOG line.

### Task 8: The numbers after, the manual, the handoff

**Files:**
- Modify: `docs/vivace-graph-v3-doc.org` (the chapter on backup and
  recovery: what a clean close puts on the disk, what the marker
  holds, `store-stop-kind`, the warning, that a marker deleted by
  hand vouches for the files, that a service killed at shutdown reads
  as a power loss after the boot), `docs/architecture.md` (the
  `.dirty` row of "On disk"; say "figures unchanged" if no figure
  shows the marker's content), `CLAUDE.md` (the `.dirty` paragraph;
  one line under "Engine traps" on how a test makes a power loss:
  `with-cj-boot` around the open of a copy), `tests/README.md`,
  `docs/codebase-notes.md` if its test names a changed function
- Modify: `docs/superpowers/plans/2026-12-31-checkpoints-1-close-and-marker.md`
  (the "Built" note)

- [ ] **Step 1:** `tests/perf/close-flush-bench.sh` before and after
  by turns (the commit of task 1, then this one, three times each),
  on the development host. Post both sets on #10118.
- [ ] **Step 2:** Time `open-hygiene-suite`, `memory-log-suite` and
  `detach-suite` at the two commits. A suite more than a tenth slower
  goes into the handoff with its numbers (decision 8).
- [ ] **Step 3:** `tests/coverage.sh` for the suites this plan names,
  then `tests/coverage-report.py changed DIR experiment`. Each line
  it lists gets a test or a reason in the handoff.
- [ ] **Step 4:** For each task's fix, remove it and see its test
  fail: the marker's early write, the walk at the close, the
  directory flush after the delete, the dump's flush, each system
  directory flush, the kind for a NIL identity. Note any that does
  not fail and repair the test.
- [ ] **Step 5:** Write the manual and the other documents. Run the
  codebase notes' test if a name it gives changed.
- [ ] **Step 6:** One fresh reviewer reads the whole branch against
  the spec's sections 0, 6, 9 and 16; what it finds is fixed or
  answered at the end of this plan.
- [ ] **Step 7:** Commit. Post `Ready for review:` on #10118 with
  `git diff experiment...<branch>`, what was not run (Windows, ECL,
  the whole main suite), and the numbers.


---

## Built, 2026-12-31

**Decided on the way** (each was a ruling in the build's ledger):

- The reader parses the marker's two lines by hand and reads no form
  but a string; `READ` would intern symbols from a file anyone can
  write.
- The state's `marker` slot holds the store's location, and one
  function, `%take-marker-away`, serves the disk and the memory
  abort.
- The registries, the clock's journal and the manifests flush their
  directory at every write: the type registry's lock creates its log
  empty, so "new" cannot be read from the file's absence. The
  clock's ceiling flushes its directory only when its file is new.
- The makes' refusals carry the kind too.
- The new tests' helpers are `%sfl-*`: `tests/store-files-tests.lisp`
  owns `sf-thing`.
- A make that is refused early is not retried in the same folder by
  its test: such a retry fails today on the hash tables the first
  make left. Not this unit's.

**The review of the whole branch** found the core right on Linux, and:

| Finding | What was done |
|---|---|
| A native string went to Lisp's file functions, and a Lisp namestring to the flush primitives in `snapshot`: a store in a folder whose name needs escaping could not be made or opened (Windows, where such stores open) | fixed: pathnames to Lisp, native strings to the system |
| A recovering open gave the marker this boot's identity before it had recovered, and wrote it in place | fixed: the marker found stays until the open is done, and is replaced by a rename |
| A marker write that failed part way left a marker on a clean store | fixed: the abort takes it away |
| An open of a folder with no store wrote a marker there and flushed the whole tree | fixed: no marker where no `heap.dat` is |
| The close's walk failed on what it could not open (another user's folder, a pipe) | fixed: such a file is passed over (`%posix-openable-file-p`; its Windows twin was not run) |
| A registry line whose flush failed was handed out by the next call | fixed: a registry stays unflushed until a flush succeeds, and gives no id meanwhile |
| A whole-directory copy is never flushed | unit 2 (#10119), which changes that function |

Deferred, minor: a hub's session threads and the walk; the order of
`clear-peer-pull-pending`; two marker touches without a directory
flush; the bench has no clock; three gaps in the tests; a make's
refusal with a log in doubt; a restore's manifest; which file a
failed flush names. They are listed on #10118.

**Numbers** (the development host; #10118 has the tables): one open
and close of a store costs about 0.08 s more; the close after writes
and the commit rate show no change; of three suites timed, one is a
tenth slower.

**Numbers on the production host** (2026-12-31, on its data volume,
the machine idle; `tests/perf/close-flush-bench.lisp` on the tree
before and the unit's tip by turns, three rounds, seconds):

| | before | after |
|---|---|---|
| one open and close | 0.142, 0.141, 0.137 | 0.141, 0.142, 0.143 |
| the close after 2,000 commits | 0.007, 0.007, 0.008 | 0.009, 0.009, 0.009 |
| 12,288 commits | 3.58, 3.61, 3.65 | 3.65, 3.64, 3.60 |

An open and close costs about 2 ms more there, the close after writes
1 to 2 ms, and the commit rate does not change. One flush of a 4 KiB
write takes 0.16 ms on that volume (its write cache is protected) and
0.95 ms on the development host's, which is where the 0.08 s came
from. Not measured there: the suites' wall time, and a close of a
store as large as its largest.

**Not run:** Windows (`tests/windows.sh` on `store-files-suite` and
`store-flush-suite` is owed), ECL, CCL, the whole main suite.
