# Every other engine suite on Windows: implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** approved by Kevin on 2026-12-25, to be built in one session.

**Goal:** Everything that tests the engine passes on Windows, a store moves
between Linux and Windows whichever way it was left, and the suite that
measures speed has a first record there (#10010; phase 1, unit 6, the last
of the phase).

**Architecture:** No change to the engine is planned: every failure measured
so far is in the tests or their scripts. The scripts that run whole test
systems join the one that runs single suites, with its guards. Two small
stores, one made on Linux and one on Windows, are kept as fixtures, and an
ordinary suite opens both on every platform.

**Tech stack:** Common Lisp (SBCL 2.6.11), FiveAM, Bash, tar.

**Spec:** `docs/superpowers/specs/2026-12-23-windows-port-design.md`, 4.6,
5 (unit 6), 6, 9 and 11; #10010.

## What was measured first (2026-12-24, at ae00114)

| Test system | Linux | Windows |
|---|---|---|
| `graph-db/query-test` | 250 pass, 12 s | 250 pass, 34 s |
| `graph-db/concurrency-test` | 1,764 pass, 26 s | 1,764 pass, 41 s |
| `graph-db/stress-test` | 38 pass, 33 s | 38 pass, 42 s |
| `graph-db/concurrent-stress-test` | 22 pass, 35 s | 22 pass, 83 s |
| `graph-db/rules-test` | 2,775 pass, 301 s | 2,775 pass, 549 s |
| `graph-db/spacetime-test` | 2,054 pass, 436 s | 2,006 pass, **4 fail**, 10 skip, 384 s |
| `graph-db/algorithms-test` | 159 pass, 1 skip, 13 s | 128 pass without the readers, 40 s |

Windows ran them one at a time with a 2 GB heap, Linux all at once; no
larger page file was needed. The 10 skips want GEOS, which stays out.

- **The four failures are the tests' own.** Three fixtures in
  `migrate-tests.lisp` never close the clock they opened, and Windows does
  not delete a file that is open (`system-journal.log`, error 32). The
  other fixtures there close theirs. With that added `migrate-suite` passes,
  114 checks.
- **`mvcc-suite`: 181 of 184 checks.** Two of the three errors are the
  archive of the old store: it holds macOS's `._*` leftovers, one named
  `._.`, a name an ordinary Windows call cannot delete. The third is a
  direct call of `geteuid`. With trial fixes: 183 of 183, as on Linux.
- **The sweep of old test folders deletes through links on Windows.** It runs
  at the start of every test run, on the folders in the temporary directory
  that are a day old and have a test's name. A junction or a folder link with
  such a name, or a junction inside such a folder: the file behind it was
  gone. It knows a link by its true name, which on Windows is the link's own.
  `sweep-skips-symlinks` fails there, though for a second reason: Git's `ln
  -s` makes a copy and no link. With trial fixes: 17 of 17, and all three
  kinds of link are left alone.
- **A store moves in both directions, however it was left.** Closed, left
  open, and killed half way through the writes of a commit: each was read
  in eleven ways on the other system, equal to a store that never moved,
  took a commit there, and the first three went back to Linux and took
  another. Both of Windows' `tar`s and Linux's keep the holes, so three
  stores take 5 MB on disk and 33 KB as an archive. `docs/windows.md` says
  today that most tools do not keep them. A snapshot made on one system
  replays on the other, in both directions.
- **A store holds the path it was made in,** in five small files
  (`struct.dat`), and an archive the name of the user who packed it.
- **The scripts CI runs work on Windows:** `load-examples.sh`,
  `saved-image-ids.sh`, `adopt-links.sh` (with a registry given to it) and
  `check-build-warnings.sh` (no warnings; without `graph-db/algorithms-io`,
  which needs the two libraries below).
- **`graph-db/algorithms-test` cannot be loaded** without two libraries that
  are not on the laptop. `ql:quickload`, which the runners use, would fetch
  them without a word.
- **The speed suite runs whole.** At small scale: 159 rows, 124 s, a 2 GB
  heap. One commit an operation gives 304 a second, all in one commit
  14,970. At full scale, one run: 162 rows, 621 s, never less than 61 GB of
  the disk free. Most of the rows both have are faster than on
  `linux-xen-1`, which is another machine. What commits is slower: 297 a second
  against 1,965 for one commit an operation, and eight graphs that commit at
  once reach 415 a second together against 11,816. Why more graphs do not
  help here is not known; the cost of one commit is #10026.
- **Stopping works for a whole system too.** When its time is up, or the
  disk is low, the SBCL below the script is gone within a second.
- **`graph-db/geos-test` without GEOS:** 79 pass, 40 skip, 4 fail, because two
  tests name the folders `/usr` and `/tmp`. It stays out, as the design says.

## Choices to check

These are proposals of this plan, not decisions made before it.

1. **One list and one command for everything.** `tests/windows-suites.txt`
   takes test systems too, by name (`graph-db/rules-test`), and
   `tests/windows.sh` runs each in an image of its own with the guards the
   suites have. The run after every merge of `experiment` grows by
   about 20 minutes.
2. **The moved stores are kept as fixtures,** under 100 KB in all, and an
   ordinary suite opens them on every platform, so CI checks the Windows one
   on Linux. The other way, a script that needs both systems at once, would
   run only when someone thinks of it. The cost: a change of the storage
   format, or of the classes the fixtures use, needs both made again, with a
   script this plan adds.
3. **The sweep of old test folders uses the engine's own tree delete on
   Windows.** So `graph-db/test-scratch` depends on `graph-db/core` there,
   and on nothing elsewhere, as now.
4. **The record of speed is a full run on the laptop,** under the alias
   `windows-laptop-1`, blessed by the ritual of `docs/perf-baselines.md`:
   three runs, the middle one kept. It has nothing to be compared with, and
   gates only later runs on the same machine.
5. **Nothing here goes to `experiment` early.** The unclosed clock and the
   link-following sweep do no harm on Linux.

**Not in this unit:** the four cross-process replication harnesses and
`slave-connection-suite` (#10011); REST and the GUI, with the default path
of `visualize` (#10012); `graph-db/geos`, which the design leaves out;
`tests/spacetime/migrate-across-versions.sh`, whose first half is an engine
from before the port.

## Global constraints

- Lisp: spaces only, 80 columns at most, terse comments that point at the
  spec or an issue.
- Public repository: no host names, and no private project is named, in
  code, docs, commit messages, fixtures or issues. A fixture must hold no
  path or user name of the machine that made it.
- No assertion is changed to pass. A test helper or a fixture may have a
  Windows arm, and a fixture may close what it opened.
- If a suite turns out to need a change to the engine, it gets a test of its
  own that failed first, and Linux keeps its behaviour.
- FiveAM names share one package: grep `tests/` before naming a test.
- On Windows one image that maps files runs at a time, and stops when less
  than 20 GB of the disk is free.
- Nothing is fetched from Quicklisp without Kevin's yes. `ql:quickload`
  fetches what is missing without asking, so no runner is started for a
  system whose libraries are not all there.
- One branch off `windows-port`: `suites-10010`. `origin/experiment` is
  merged into `windows-port` first. Nothing is pushed.
- Every commit that changes source changes a doc: the CHANGELOG under
  "Unreleased", and `docs/windows.md` where it says otherwise today.

"Linux check: SUITES" means what it does in
`2026-12-23-windows-first-store.md`, "The Linux check". "Run: NAME" means
`tests/windows.sh NAME` on Windows.

## Review focus

1. **A store killed in the middle of a commit on one system and opened on
   the other.** All of the commit is there, or none of it. Task 4.
2. **A test folder older than a day that holds a link,** or is one. The
   sweep leaves what is behind it. Task 2.
3. **A test system that hangs, or fills the disk.** The runner stops it,
   names it as failed, and goes on to the next. Task 3.
4. **A test system that cannot be loaded, or whose name is wrong.** It is
   reported as failed, never as passed with no checks. Task 3.
5. **A temporary folder whose path has a space and Cyrillic letters,** as a
   user's own on Windows may. The fixtures unpack there and the systems run.
   Tasks 3 and 4.

## Files

| File | What changes |
|---|---|
| `tests/spacetime/migrate-tests.lisp` | its three fixtures close their clock |
| `tests/mvcc-tests.lisp` | the unpacking of the old store; the locked folder |
| `tests/scratch.lisp`, `graph-db.asd` | the sweep stops at links on Windows |
| `tests/scratch-cleanup-tests.lisp` | makes real links on Windows; a new test |
| `tests/windows.sh`, `tests/windows-suites.txt` | test systems too |
| `tests/run-system-tests.sh` | fails when a system ran no checks |
| `tests/run-suite-test.sh` | checks for both |
| `tests/spacetime/adopt-links.sh`, `tests/rules/run-test.sh` | `tests/env.sh`, as the others |
| `tests/store-exchange-tests.lisp`, `tests/store-exchange.sh` | new: the suite, and the maker of its fixtures |
| `tests/fixtures/store-from-linux.tar.gz`, `store-from-windows.tar.gz` | new |
| `tests/perf/results/baseline-windows-laptop-1-g5.report` | new |
| `docs/windows.md`, `tests/README.md`, `docs/perf-baselines.md`, `CHANGELOG.md` | what is true now |

### Task 1: Tests that leave a file open, or call Linux directly

**Files:** `tests/spacetime/migrate-tests.lisp`, `tests/mvcc-tests.lisp`,
`tests/windows-suites.txt`.

**Interfaces:** uses `pcd-root-p` and `(pcd-chmod path mode)` of
`tests/peer-compact-tests.lisp`, which have Windows arms: on Windows
`#o500` holds the first file of the folder open, so nothing can delete it.

- [ ] **Step 1: See them fail.** Run: `mvcc-suite`, and
  `graph-db/spacetime-test`. Expected: three errors: `geteuid` is undefined,
  and twice `._.` cannot be deleted; and the four spacetime tests with
  `system-journal.log` "being used by another process".
- [ ] **Step 2: Close the clock** with `(graph-db:close-system-clock clock)`
  after the graph is closed, inside the clean-up form, as
  `a-link-claim-is-read-as-of-an-epoch` does, in `with-mg-clock-graph`,
  `mg-epochs-carried` and `mg-as-of-epoch-reads-carried`.
- [ ] **Step 3: `extract-v1-fixture` leaves out macOS's `._*` entries:**
  `"--exclude=._*"` among the arguments of `tar`, on every platform. The
  fixture itself stays as it is. `extract-v2-fixture` has none and stays.
- [ ] **Step 4: `a-failed-migration-it-cannot-clear-reports-the-failure`**
  asks `pcd-root-p` and calls `pcd-chmod` in place of `geteuid` and `chmod`.
  Its assertions stay.
- [ ] **Step 5: Run both again.** Expected: `mvcc-suite` 183 checks, 0
  failures; spacetime with 0 failures and 10 skips, all "GEOS not available".
- [ ] **Step 6: Add `mvcc-suite` to the list. Linux check:** `mvcc-suite`,
  `type-id-width-suite`, `graph-db/spacetime-test` (2,054 checks). **Commit**
  (`tests close the clock they opened, and the old store unpacks on
  Windows`).

### Task 2: A sweep that stops at links

**Files:** `tests/scratch.lisp`, `graph-db.asd`,
`tests/scratch-cleanup-tests.lisp`, `tests/windows-suites.txt`.

**Interfaces:** uses `graph-db::%link-p` (true for a symbolic link or a
junction, a folder's or a file's) and `graph-db::%delete-store-tree`
(deletes a tree, never through a link), and `%make-directory-link target
link` of `tests/suite.lisp`.

- [ ] **Step 1: `make-symlink` makes real links on Windows:** through
  `%make-directory-link` for a folder and `CreateSymbolicLinkW` with flag 2
  for a file, false where this user may not. `sweep-skips-symlinks` stays as
  it is.
- [ ] **Step 2: Write the failing test** `sweep-stops-at-a-link-inside`:

```lisp
(test sweep-stops-at-a-link-inside
  "An old folder goes; what a link in it points to stays (GH #10010)."
  (with-temp-directory (root)
    (let* ((outside (merge-pathnames "outside/" root))
           (keep (merge-pathnames "keep.txt" outside))
           (old (merge-pathnames "graph-db-test-old/" root)))
      ;; KEEP is written; OLD holds a file and a link to OUTSIDE.
      (is (= 1 (graph-db-test-scratch:sweep-stale-scratch
                :root root :max-age-seconds most-negative-fixnum)))
      (is-false (uiop:directory-exists-p old))
      (is-true (probe-file keep)))))
```

  On Windows it plants a junction too, with `%sf-junction`.
- [ ] **Step 3: Run: `scratch-cleanup-suite`.** Expected: both link tests
  fail on Windows, and what the links point to is gone.
- [ ] **Step 4: Implement.** On Windows the sweep asks `%link-p` in place
  of comparing true names, which are the same for a link there, and deletes
  with `%delete-store-tree`. In `graph-db.asd`, `graph-db/test-scratch`:
  `:depends-on ((:feature :win32 :graph-db/core))`.
- [ ] **Step 5: Run it again.** Expected: PASS.
- [ ] **Step 6: Add it to the list. Linux check:** `scratch-cleanup-suite`,
  and that `graph-db/test-scratch` loads alone. **Commit** (`the sweep of
  old test folders stops at links on Windows`).

### Task 3: Whole test systems in the Windows run

**Files:** `tests/windows.sh`, `tests/run-system-tests.sh`,
`tests/run-suite-test.sh`, `tests/windows-suites.txt`,
`tests/spacetime/adopt-links.sh`, `tests/rules/run-test.sh`,
`docs/windows.md`, `tests/README.md`.

**Interfaces:** in the list and on the command line of `tests/windows.sh` a
name with a `/` is an ASDF test system, run by `tests/run-system-tests.sh`;
any other is a child of `graph-db-suite`, as now. Its log is
`graph-db-query-test.log`, the `/` as `-`. `ok NAME (N checks)` and
`FAILED NAME (...)` as now.

- [ ] **Step 1: Write the failing checks** in `tests/run-suite-test.sh`,
  which tests `tests/windows.sh` already. For `graph-db/query-test`:
  `ok graph-db/query-test (250 checks)`, also with `TMPDIR` set to a folder
  named `An Na їжак`. For what goes wrong, each `FAILED NAME (...)` with the
  reason and exit 1: `graph-db/no-such-test`; `SUITE_TIMEOUT=3` with
  `graph-db/query-test`, after which the SBCL it had started is gone; and
  `graph-db/test-scratch`, a system that loads and has no checks.
- [ ] **Step 2: Run it.** Expected: the new checks fail, and the old ones
  pass.
- [ ] **Step 3: Implement in `one`:** the runner by the name, the log and
  the folder by the name with `-`. Nothing else differs: the guard on the
  disk, the time limit, the folder of its own. The image with the main
  suite is built only when a name without `/` is asked for.
- [ ] **Step 4: A system with no checks fails.** `tests/run-system-tests.sh`
  returns 1 for a system whose output has no `Did N checks` with N above 0.
- [ ] **Step 5: Run `tests/run-suite-test.sh` again.** Expected:
  `all checks passed`.
- [ ] **Step 6: The two scripts that build a source registry themselves,**
  `adopt-links.sh` and `rules/run-test.sh`, take it, the heap and native
  paths from `tests/env.sh`. A registry the caller set still wins in the
  first, as CI needs. Expected on Windows: `adopt-links: PASS`; one rules
  test passes.
- [ ] **Step 7: The list gets** `graph-db/query-test`,
  `graph-db/concurrency-test`, `graph-db/spacetime-test`,
  `graph-db/rules-test`, `graph-db/stress-test`,
  `graph-db/concurrent-stress-test` and `graph-db/acid-test`. Run all seven.
  Expected: 250, 1,764, 2,020, 2,775, 38, 22 and 67 checks.
- [ ] **Step 8: Linux check:** `tests/windows.sh graph-db/query-test
  mvcc-suite`, `tests/run-system-tests.sh graph-db/query-test`,
  `tests/spacetime/adopt-links.sh` with and without a registry set.
  **Commit** (`the Windows run takes whole test systems`).

### Task 4: A store from the other system

**Files:** `tests/store-exchange-tests.lisp` (new), `tests/store-exchange.sh`
(new), the two fixtures (new), `graph-db.asd`, `tests/windows-suites.txt`,
`tests/README.md`.

**Interfaces:** uses `%cs-fill`, `%cs-commit`, `%cs-state`, `*cs-steps*` of
`tests/commit-steps-tests.lisp` (`%cs-state` reads a store in each of eleven
ways: scan, edges, unique, index, range, view rows and totals, near,
vectors, counts), and `%af-call-swapping`. Produces `store-exchange-suite`.

A fixture is an archive with three folders, each with a `store/` and its
`system/`: `closed` (filled, one commit, closed), `open` (the same, and the
process ended without closing it) and `killed` (closed, then a second commit
whose process was ended before `(graph-db::store-planned-steps 2)`, half way
through its writes).

`(%sx-turn n)` is what visit N writes: 0 fills the store and commits; each
later one changes an item's size and label, adds an edge, and makes or
deletes an item. No two rows of the view have the same key, since equal ones
come in the order of their ids. `(%sx-home n)` returns what `%cs-state`
gives after each visit up to N in a store that never moved, made in the same
image: that is what the moved one is compared with.

- [ ] **Step 1: The maker.** `tests/store-exchange.sh FILE DIR` makes the
  three folders in the new folder DIR, each in images of its own, and packs
  them with `tar -S --owner=0 --group=0 --numeric-owner`. The path DIR goes
  into the stores, so it is one that says nothing. The script fails, and
  leaves no archive, when one is over 100 KB, or when a file below 1 MB in
  the stores, or the archive's listing, holds the user's name, the home
  folder or the machine's name.
- [ ] **Step 2: Make both fixtures,** in `/var/tmp/store-exchange` on Linux
  and in `C:/store-exchange` on Windows. Look at each one's listing and
  its five `struct.dat` by hand before the commit: it is a public
  repository. Expected: 20 to 40 KB each.
- [ ] **Step 3: Write the tests:** each for both fixtures.

```lisp
(test a-moved-store-reads-as-one-made-here ...)        ; closed
(test a-moved-store-that-was-left-open-is-whole ...)   ; open
(test a-moved-store-killed-in-a-commit-recovers ...)   ; killed
```

  Each unpacks a fixture, opens the store with the system directory that came
  with it, and asserts: `%cs-state` is `equal` to `%sx-home`'s at that
  point; and after one more visit, a close and an open it is again. In the
  third the second commit is there whole.
- [ ] **Step 4: The same for a snapshot,** `a-moved-snapshot-replays`: the
  maker also leaves the snapshot of `closed`, and `recreate-graph` of it into
  a new store reads the same (measured in both directions: no difference).
- [ ] **Step 5: Watch them fail:** the first two and the snapshot's against
  the state one visit further; the third with the waiting `.txn` file deleted
  before the open.
- [ ] **Step 6: Run: `store-exchange-suite`.** Expected: PASS on Windows, also
  with `TMPDIR` set to a folder named `An Na їжак`, with less than 20 GB of
  the disk taken at any moment (measured: three stores unpacked take 5 MB).
- [ ] **Step 7: Add it to the list. Linux check:** the same suite. **Commit**
  (`a store made on Linux opens on Windows, and the other way round`).

### Task 5: The algorithms

**Needs Kevin's yes first,** to fetch two libraries from Quicklisp to the
laptop: `cl-yacc` (18,616 bytes) and `parse-number` (6,214 bytes). Without
them only `algorithms-io`, the reader of GML and Pajek files, cannot be
loaded.

- [ ] **Step 1: Fetch the two,** and nothing else: first the dry run of what
  `ql:quickload :graph-db/algorithms-test` would take.
- [ ] **Step 2: Run: `graph-db/algorithms-test`.** Expected: 160 checks, one
  skip (no Graphviz on the laptop). The 128 that need no reader pass today.
- [ ] **Step 3:** What fails in `io-tests` is the tests' or the reader's: a
  line's end or a path. Each fix has a test that failed first. The default
  path of `visualize` stays for #10012.
- [ ] **Step 4: Add it to the list; `docs/windows.md` names the two
  libraries. Commit** (`the algorithms on Windows`).

If the answer is no, or has not come, the rest of the unit is built and
merged without this task, and #10010 stays open for it.

### Task 6: A first record of speed

**Files:** `tests/perf/results/baseline-windows-laptop-1-g5.report` (new),
`docs/perf-baselines.md`, `docs/windows.md`.

- [ ] **Step 1: A small run** (`:scale :small`) with the suite's heap, to
  see that every bench runs. Expected: 159 rows in about two minutes.
- [ ] **Step 2: Three full runs** (`:scale :normal`) from a fresh worktree,
  with nothing else running on the laptop and on mains power, under
  `VG_PERF_HOST=windows-laptop-1`. Expected: 162 rows and about 11 minutes each.
- [ ] **Step 3: Bless the middle one** with `bless-perf-baseline`, then
  `check-perf` of the other two against it. Expected: within the
  tolerances; a label that is not gets a line in `docs/perf-baselines.md`,
  no wider tolerance.
- [ ] **Step 4: Docs.** `docs/perf-baselines.md` gets the machine (kind of
  processor, RAM and disk; no name), the heap and the power plan.
  `docs/windows.md` gets one table: ten rows a user would ask about, with
  the numbers of `linux-xen-1` beside them and the sentence that the two
  machines differ, so the ratio is no measure of the port. Two of the rows
  are the slow ones: a commit an operation, and eight graphs at once.
  **Commit**
  (`a first record of speed on Windows`).

### Task 7: The whole of it

- [ ] **Step 1: Docs.** `docs/windows.md`: the first paragraph (every engine
  suite passes; what is left is replication, REST and the GUI), how a store
  is moved and in which states, the run's new names and its time.
  `tests/README.md`: the exchange suite and its maker, systems in
  `tests/windows.sh`. The list's header: only #10011 and #10012 are left.
  The design's section 6: no larger page file was needed. The CHANGELOG.
- [ ] **Step 2: On Windows** `tests/windows.sh`: everything in the list.
- [ ] **Step 3: The scripts CI runs, and the kills,** one at a time on
  Windows: `tests/check-build-warnings.sh`, `tests/load-examples.sh`,
  `tests/saved-image-ids.sh`, `tests/spacetime/adopt-links.sh`,
  `tests/commit-kill.sh`, `tests/count-journal-kill.sh` (both backends),
  `tests/lhash-split-kill.sh`. Before Task 5 the first is given its systems
  by name, without `graph-db/algorithms-io`.
- [ ] **Step 4: Linux check:** `store-exchange-suite`,
  `scratch-cleanup-suite`, `mvcc-suite`, `type-id-width-suite`,
  `commit-steps-suite`, every test system in the list,
  `tests/check-build-warnings.sh`, `tests/run-suite-test.sh`.
  `type-id-width-suite` checksums whole sparse stores: on a loaded host it
  ran past 95 seconds, so it gets ten minutes.
- [ ] **Step 5: Coverage.** If a file of the engine changed:
  `tests/coverage.sh` and `tests/coverage-report.py changed` on both
  systems, and each line no test ran gets a test or a reason. For each fix,
  take it out and watch its test fail.
- [ ] **Step 6: One fresh reviewer** of the whole branch, with this plan,
  the spec and the review focus. One pass of fixes, each with a test that
  failed first.
- [ ] **Step 7: Merge into `windows-port`,** close #10010, update #10003
  with what the first phase gave. Pushing waits for Kevin's word.
