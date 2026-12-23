# The first store on Windows: implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** carried out on 2026-12-23 and merged into `windows-port`; the
boxes below were not ticked one by one. What was decided differently on
the way is listed on #10007.

**Goal:** A graph store is made, committed to, closed and reopened with
its data on Windows, with SBCL (#10003, phase 1, units 1 to 3).

**Architecture:** `win32.lisp` and `win32-map.lisp` stand in for
`posix.lisp` on Windows and define the same functions over the Windows
API. `mmap.lisp` stops calling `mmap` itself and calls six mapping
operations that each platform defines. A file grows on Windows by views
added to the tail of a reserved window, and the operations ask Windows
which views a window holds, so nothing tracks them.

**Tech stack:** Common Lisp (SBCL 2.6.11), CFFI, FiveAM, Bash (Git Bash
on Windows).

**Spec:** `docs/superpowers/specs/2026-12-23-windows-port-design.md`,
cited as "spec 4.2" and so on. Units 4 to 6 (recovery, copies and
restore, every other suite) get a plan of their own after this one.

## Global constraints

- Lisp: spaces only, 80 columns at most, terse comments that point at the
  spec or #10003.
- Public repository: no host names, and no private project is named, in
  code, docs, commit messages or issues.
- Linux and macOS behave as before. `linear-hash.lisp` and `backup.lisp`
  do not change.
- SBCL only on Windows, 64-bit, Windows 10 version 1803 or later. The
  `#+ccl`, `#+ecl` and `#+lispworks` arms stay.
- Offsets and sizes are `:int64` or `:uint64`, never `:long`. Paths go to
  the wide-character calls, encoded `:utf-16le`.
- An error names the call, the path where there is one, and Windows'
  error code.
- No C is compiled, and OpenSSL is not needed.
- No test is changed to pass. One that cannot apply on Windows is skipped
  there with `(skip "reason")`.
- FiveAM names share one package: grep `tests/` before naming a test or a
  helper. New ones here start with `w32-`.
- Each unit is a branch off `windows-port` (`windows-port-runner`,
  `windows-port-files`, `windows-port-mapping`). `origin/experiment` is
  merged into `windows-port` before each. Nothing is pushed.
- Every commit that changes source changes a doc: the CHANGELOG under
  "Unreleased", and `docs/windows.md`.

**The Linux check.** Windows cannot show that Linux still works, and
nothing is pushed for CI to test. A step that says "Linux check: SUITES"
means: `git bundle create` the branch, copy it to a Linux host with SBCL,
clone it into a fresh `mktemp -d` there, and run `tests/run-suite.sh` for
each suite, two at a time.

## Review focus

1. **A store in a folder whose name has Cyrillic letters, a space and
   square brackets** (a Windows user's own folder may). It opens and
   reopens like any other. Task 7.
2. **Another program holds a new file for a moment** (a virus scanner).
   The rename waits for it, up to a second, then signals an error with
   the path and code 32. Task 3.
3. **A file longer than 4 GiB.** Writes, sizes and growth past that point
   land where they should. Tasks 3 and 6.
4. **A disk without sparse files** (a USB stick with exFAT). Making a
   store is refused with an error that says so, and leaves no 1 GB file
   behind. Task 6.
5. **A second program opens a store that is open.** It is refused as on
   Linux, not let in and not left hanging. Task 7.

## Files

| File | What it is for |
|---|---|
| `tests/env.sh` (new) | what the runners share: the source registry, the heap |
| `tests/features.lisp` (new) | features the tests need before anything loads |
| `tests/windows.sh`, `tests/windows-suites.txt` (new) | the suites that pass on Windows, and their runner |
| `win32.lisp` (new) | files, locks, names, links, random bytes, boot identity |
| `win32-map.lisp` (new) | the six mapping operations |
| `posix.lisp` | gains its six operations, `%mark-sparse`, `%system-random-bytes` |
| `mmap.lisp` | calls the operations |
| `tests/win32-tests.lisp` (new) | what only Windows can show |
| `docs/windows.md` (new) | running on Windows: needs, limits, memory, tests |

---

## Unit 1: the test runner (`windows-port-runner`)

### Task 1: The runners work in Git Bash

**Files:**
- Create: `tests/env.sh`, `tests/features.lisp`
- Modify: `tests/run-suite.sh`, `tests/run-system-tests.sh`,
  `tests/run-suite-test.sh`, `tests/coverage.sh`,
  `tests/check-build-warnings.sh`, `tests/load-examples.sh`,
  `graph-db.asd` (top), `CHANGELOG.md`

**Interfaces:**
- Produces, in `tests/env.sh`, to be sourced: `native_path PATH` prints
  PATH as SBCL reads it (`cygpath -m` where there is one, else PATH);
  `source_registry DIR [EXTRA]` prints a `CL_SOURCE_REGISTRY` value for
  the tree DIR and then EXTRA and the inherited configuration, joined
  with `;` on Windows and `:` elsewhere; `TEST_HEAP`, from
  `GRAPH_DB_TEST_HEAP`, else 2048 on Windows and 16384 elsewhere.
- Produces: `tests/features.lisp`, which pushes `:drakma-no-ssl` on
  Windows. Every runner loads it before any system.

- [ ] **Step 1: See the runner fail.**
  Run: `tests/run-suite.sh geohash-suite; echo $?`
  Expected: `Component :GRAPH-DB/TEST not found`, then 1.
- [ ] **Step 2: Write `tests/env.sh` and `tests/features.lisp`,** and use
  them in the six runners in place of their own `CL_SOURCE_REGISTRY` and
  heap. `coverage.sh` passes `COVER_EXTRA_REGISTRY` as EXTRA.
  `run-suite-test.sh` compares with `native_path "$HERE"`.
- [ ] **Step 3: In `graph-db.asd`, before the first `defsystem`,** push
  `:hunchentoot-no-ssl` when `:win32` is a feature (spec 4.6).
- [ ] **Step 4: Run it again.**
  Run: `tests/run-suite.sh geohash-suite; echo $?`
  Expected: `graph-db from C:/.../vivace-graph/`, 82 checks, 0.
  Run: `tests/run-suite-test.sh; echo $?`
  Expected: every line `ok`, 0.
- [ ] **Step 5: Linux check:** `geohash-suite`, and
  `tests/run-suite-test.sh`.
- [ ] **Step 6: Commit** (`tests: the runners work in Git Bash (#10003)`).

### Task 2: The suites that pass on Windows, in one command

**Files:**
- Create: `tests/windows.sh`, `tests/windows-suites.txt`,
  `docs/windows.md`
- Modify: `tests/README.md`, `CHANGELOG.md`

**Interfaces:**
- Consumes: `tests/run-suite.sh`, `tests/env.sh`.
- Produces: `tests/windows.sh` runs each suite in the list, each in an
  image of its own, two at a time, printing `ok SUITE (N checks)` or
  `FAILED SUITE (its log)`; exit 0 only when all passed.
  `tests/windows.sh SUITE...` runs those. `tests/windows.sh --rest` runs
  every child of `graph-db-suite` that is not in the list, and always
  exits 0: it says what a unit can add.
- The list holds one suite a line; `#` starts a comment.

- [ ] **Step 1: Write the list** with the eight that pass today:
  `perf-check-suite`, `codebase-notes-suite`, `ci-tiering-suite`,
  `peer-merge-suite`, `geohash-suite`, `geometry-ops-suite`,
  `geometry-suite`, `serialize-suite`.
- [ ] **Step 2: Write `tests/windows.sh`.** A suite that does not exist is
  a failure (`run-suite.sh` exits 2).
- [ ] **Step 3: Run it.**
  Run: `tests/windows.sh; echo $?` Expected: eight `ok` lines, 0.
  Run: `tests/windows.sh geohash-suite no-such-suite; echo $?`
  Expected: one `ok`, one `FAILED`, 1.
- [ ] **Step 4: Write `docs/windows.md`:** what works so far, what it
  needs (spec 6), memory (spec 7), how to run the tests.
- [ ] **Step 5: Commit,** then merge the branch into `windows-port`.

---

## Unit 2: file calls (`windows-port-files`)

### Task 3: Files, locks and renames

**Files:**
- Create: `win32.lisp`, `tests/win32-tests.lisp`
- Modify: `graph-db.asd` (the component named `posix` takes
  `:pathname "win32"` on Windows, so that nothing that depends on it
  changes), `posix.lisp`, `tests/posix-tests.lisp`, `tests/suite.lisp`
  (`%truncate-file` calls `%posix-ftruncate`)

**Interfaces, produced:**
- `win32-error`, a condition under `error`, with readers
  `win32-error-call`, `win32-error-path`, `win32-error-code`.
- With `posix.lisp`'s signatures and results: `%posix-open`,
  `%posix-close` (0, or -1 when refused), `%posix-flock`, `%posix-lseek`,
  `%posix-write`, `%posix-pwrite`, `%posix-ftruncate`,
  `%posix-write-octets`, `%posix-pwrite-octets`,
  `%posix-extend-file-backing`, `%posix-file-size-fd`, `%posix-fchmod`
  (does nothing), `%posix-rename`, `%posix-page-size`, `%file-size`; the
  constants `+o-rdonly+ +o-wronly+ +o-rdwr+ +o-creat+ +o-trunc+
  +seek-set+ +seek-end+ +lock-ex+ +lock-nb+`; the same NOTINLINE set.
- `%mark-sparse (fd)`, on both platforms. POSIX: returns T, calls
  nothing. Windows: `FSCTL_SET_SPARSE`; signals `win32-error`.

What the signatures do not say:
- **Paths:** a pathname goes as its native namestring. A string is a Lisp
  namestring, so it is parsed first (`br^[1]ack` is `br[1]ack`), unless
  that makes it wild, when it goes as it is.
- **Open:** share mode 7, and read and write access as the flags say,
  never delete access (spec 4.3).
- **`%posix-pwrite`** puts the file position back: Windows moves it.
- **`%posix-file-size-fd`** asks for the size and leaves the position
  alone. `%posix-extend-file-backing` writes its zero byte at an offset,
  and never sets the end of the file, which could shorten it.
- **Lock:** `LockFileEx` on one byte at offset 2^62; error 33 is "held".
- **Rename:** `SetFileInformationByHandle`, class 22, flags 3, on a
  handle opened with delete access and backup semantics.
- **The retry:** error 32 only, every 50 ms for up to a second.
- **`%posix-page-size`** is the reservation step, 65536.

- [ ] **Step 1: Write the portable tests** in `tests/posix-tests.lisp`.

```lisp
(test w32-pwrite-past-four-gigabytes
  "A file offset is 64 bits wide on every platform (#10003)."
  (with-temp-directory (dir)
    (let* ((path (merge-pathnames "far.bin" dir))
           (at (+ (ash 1 32) 5))
           (fd (%open-rw path)))
      (unwind-protect
           (progn
             (graph-db::%mark-sparse fd)
             (is (= 3 (graph-db::%posix-pwrite-octets
                       fd (%octets 1 2 3) at)))
             (is (= (+ at 3) (graph-db::%posix-file-size-fd fd))))
        (graph-db::%posix-close fd))
      (with-open-file (in path :element-type '(unsigned-byte 8))
        (file-position in at)
        (is (= 1 (read-byte in)))))))

(test w32-extending-never-shortens
  (with-temp-directory (dir)
    (let ((fd (%open-rw (merge-pathnames "long.bin" dir))))
      (unwind-protect
           (progn
             (graph-db::%posix-write-octets
              fd (make-array 100 :element-type '(unsigned-byte 8)
                                 :initial-element 7))
             (graph-db::%posix-extend-file-backing fd 50)
             (is (= 100 (graph-db::%posix-file-size-fd fd))))
        (graph-db::%posix-close fd)))))
```

  And `w32-rename-replaces-a-file-that-is-open`: a target that
  `%posix-open` holds is replaced, and the name has the new octets.
- [ ] **Step 2: Write the Windows tests** in `tests/win32-tests.lisp`
  (`w32-suite`, a component of `graph-db/test` on Windows only). A Lisp
  stream holds the target of a rename:
  - `w32-rename-waits-for-a-holder`: another thread closes it after 0.3
    s; the rename succeeds and the name has the new octets.
  - `w32-rename-gives-up`: it stays open; `win32-error`, code 32, after
    0.9 to 3 s, and both files are as they were.
  - `w32-other-errors-are-not-retried`: renaming a missing file signals
    code 2 within 0.5 s.
- [ ] **Step 3: Skip** `posix-open-creates-with-exactly-the-requested-mode`
  on Windows, with the reason "Windows files have no mode; they inherit
  their folder's permissions".
- [ ] **Step 4: See them fail.**
  Run: `tests/run-suite.sh posix-suite` Expected: undefined alien `open`.
- [ ] **Step 5: Write `win32.lisp`'s part of the interface,** and
  `%mark-sparse` in `posix.lisp`.
- [ ] **Step 6: Run them.** `tests/run-suite.sh w32-suite` passes. In
  `posix-suite` only the data-extents and allocated-size tests fail.
- [ ] **Step 7: Take the retry out and see `w32-rename-waits-for-a-holder`
  fail;** put it back.
- [ ] **Step 8: Linux check:** `posix-suite`. **Commit.**

### Task 4: Names, links, holes, random bytes and the boot

**Files:**
- Modify: `win32.lisp`, `posix.lisp`, `utilities.lisp:11`
  (`get-random-bytes` calls `%system-random-bytes`),
  `tests/posix-tests.lisp`, `tests/win32-tests.lisp`, `tests/suite.lisp`

**Interfaces, produced:**
- `%system-random-bytes (count)`, a fresh octet vector. POSIX: today's
  read of `/dev/urandom`. Windows: `BCryptGenRandom`.
- As in `posix.lisp`: `%native-path`, `%posix-fsync-directory`,
  `%posix-readlink`, `%posix-realpath`, `%posix-unlink`, `%posix-rmdir`,
  `%posix-directory-p`, `%posix-directory-names`, `%posix-data-extents`,
  `%posix-allocated-size`, `boot-identity`. Paths that come back have
  forward slashes and no `\\?\` prefix.
- In `tests/suite.lisp`: `%make-sparse-file (path)`, an empty file that
  is sparse on every platform.

What the signatures do not say:
- `%posix-unlink` removes a link to a directory as a link
  (`RemoveDirectoryW`) and never touches its target.
- `boot-identity`: the boot number alone would match on two machines. It
  is the MD5, in hex, of the registry's `MachineGuid` and the boot number
  at `#x7FFE02C4`, so a store's files do not carry the machine's id.

- [ ] **Step 1: Write the portable tests:**
  - `w32-directory-names-are-whole`: files named `plain.txt`, `.dot` and
    `Київ.txt` come back as those three names, no `.` or `..`.
  - `w32-realpath`: `a/../a/f.txt` gives the path of `a/f.txt`, a missing
    file NIL.
  - `w32-links`: `%posix-readlink` of a file is NIL, of a link to a
    folder its target; `%posix-unlink` removes the link, and the folder
    and its file stay. Skipped where Windows does not let the user make
    links (error 1314).
  - `w32-rmdir-refuses-a-full-folder`: signals, and the file stays.
  - `w32-random-bytes`: 16 octets, and two calls differ.
  - `w32-boot-identity-holds`: a string of 1 to 63 characters, the same
    twice.
- [ ] **Step 2: Have the two sparse tests make their file** with
  `%make-sparse-file` and open it with `:if-exists :overwrite`: a Lisp
  stream makes a dense file on Windows. Their assertions stay as they
  are.
- [ ] **Step 3: See them fail, write the functions, see them pass.**
  Run: `tests/run-suite.sh posix-suite` Expected: every check passes, one
  test skipped.
- [ ] **Step 4: Linux check:** `posix-suite`.
- [ ] **Step 5: Add what now passes to the list:** `posix-suite`,
  `w32-suite`, and what `tests/windows.sh --rest` reports.
- [ ] **Step 6: Commit,** then merge the branch into `windows-port`.

---

## Unit 3: mapping (`windows-port-mapping`)

### Task 5: Six operations between `mmap.lisp` and the platform

No behaviour changes. Tested on Linux; Windows still cannot map.

**Files:**
- Modify: `posix.lisp`, `mmap.lisp`, `tests/segment-tests.lisp`,
  `tests/suite.lisp`

**Interfaces, produced in `posix.lisp`,** all NOTINLINE:

| Operation | Does | Returns |
|---|---|---|
| `%map-reserve (length)` | reserve a window, no access | its base |
| `%map-file (base length fd)` | map the first LENGTH bytes at BASE | BASE |
| `%map-grow (base old-length new-length fd)` | map up to NEW-LENGTH | BASE |
| `%map-claim (address length)` | reserve at ADDRESS, or elsewhere where a hint is all there is | where it landed |
| `%map-flush (base length fd)` | put what was written on disk | 0, or -1 |
| `%map-release (base length)` | give the range back | 0, or -1 |

The first four signal on failure and leave what was mapped as it was.
After this task `mmap.lisp` names no `+prot-`, `+map-` or `+ms-`
constant. The `:sync` keywords of `sync-region` and `munmap-file` go: no
caller passes one. In `tests/suite.lisp`,
`%w32-occupy (address length)` returns readable, writable memory at
ADDRESS that is not the engine's.

- [ ] **Step 1: Move the calls,** flags and comments with them, from
  `mmap.lisp` into the operations. `mmap-file` calls `%mark-sparse` on a
  file it creates, before extending it.
- [ ] **Step 2: Move the tests' injection from `%posix-mmap` to the
  operations:** `with-failing-segment-reservation` counts
  `%map-reserve`, and fails it or the `%map-file` that follows;
  `mmap-file-closes-fd-on-failed-file-map` and
  `mmap-file-cleans-up-when-truename-fails` swap `%map-file`; the
  wrong-address test swaps `%map-claim` and hands back a `%map-reserve`;
  `%posix-munmap` becomes `%map-release`. Every assertion stays as it is.
- [ ] **Step 3: Linux check:** `segment-suite`, `mmap-paths-suite`,
  `allocator-suite`, `linear-hash-suite`, `posix-suite`: no failure, and
  the same number of checks as on `windows-port` before this task.
- [ ] **Step 4: Watch the moved tests still bite, on Linux:** without the
  `%map-release` in `mmap-file`'s cleanup, and then without the address
  comparison in `extend-reservation-in-place`, a segment test fails.
- [ ] **Step 5: Commit.**

### Task 6: Mapping on Windows

**Files:**
- Create: `win32-map.lisp` (a component on Windows, before `mmap`)
- Modify: `graph-db.asd`, `tests/win32-tests.lisp`,
  `tests/mmap-paths-tests.lisp`, `docs/windows.md`

**Interfaces:**
- Consumes: Task 3's handles and `win32-error`; Task 5's operations.
- Produces: the six operations on Windows, and
  `%window-regions (base length)`, a list of `(START SIZE KIND)` in
  address order, KIND one of `:view`, `:reserved`, `:free`, made by
  walking `VirtualQuery` and joining what has one allocation base.

How, where the table does not decide it (4 KiB pages; windows and claims
in steps of 64 KiB):
- **Reserve:** a placeholder (`VirtualAlloc2`, `#x42000`), LENGTH rounded
  up to 64 KiB.
- **Map:** round LENGTH up to a page, split the placeholder there unless
  that is all of it, and map a view of exactly LENGTH bytes in its place
  (`MapViewOfFile3`, `#x4000`).
- **Grow:** start at the old length rounded up to a page. If the new
  length does not pass it, there is nothing to map. If the placeholder
  there is too small because a claim added another, join them first
  (`VirtualFree`, `#x8001`). Then as Map.
- **A split followed by a refused view** is joined again before the error
  leaves, so that growth can be tried again.
- **Flush:** `FlushViewOfFile` on the part of each view inside the range,
  then `FlushFileBuffers` once.
- **Release:** unmap each view and free each placeholder that starts in
  the range. A range that starts inside a placeholder splits it there
  first. One that starts anywhere else but at a region of ours returns
  -1 and frees nothing.

- [ ] **Step 1: Write the tests.** Portable, in `mmap-paths-tests.lisp`:

```lisp
(test w32-growth-keeps-the-base-and-the-bytes
  "Growth from lengths that are no multiple of a page (#10003)."
  (with-mp-file (mf :size 10000)
    (let ((base (cffi:pointer-address (graph-db::m-pointer mf)))
          (length 10000))
      (graph-db::set-byte mf 9999 1)
      (dolist (more '(100 2000 5000 65536 1 300000))
        (graph-db::extend-mapped-file mf more)
        (incf length more)
        (is (= length (graph-db::mapped-file-length mf)))
        (graph-db::set-byte mf (1- length) 1))
      (is (= base (cffi:pointer-address (graph-db::m-pointer mf))))
      (is (eql 0 (graph-db::sync-region mf)))
      (is (= 7 (count 1 (%file-octets (graph-db::m-path mf))))))))
```

  - `w32-growth-to-the-end-of-the-window`: a file grows to exactly its
    reservation, its last byte is written and read back, and one byte
    more signals.
  - `w32-growth-past-four-gigabytes`: a window of 5 GiB, growth from 4096
    to 2^32 + 8192; a byte written at 2^32 + 5 is in the file there.
  - `w32-a-disk-without-sparse-files-is-refused`: with `%mark-sparse`
    swapped for one that signals, `mmap-file` signals an error that has
    "sparse" and the path in it, and the file is gone.

  Windows only, in `win32-tests.lisp`:
  - `w32-growth-joins-a-claimed-range`: claim after the window, then grow
    across the seam; a byte on each side reads back.
  - `w32-release-leaves-nothing`: after `munmap-file` of a file grown 50
    times, `%window-regions` of its old range is one `:free` region.
  - `w32-a-refused-view-can-be-retried`: `%map-grow` with a handle that
    is not a file signals; the same growth with the right one works.
- [ ] **Step 2: See them fail, then write `win32-map.lisp`.** The error of
  a refused `%mark-sparse` is turned into the one above in `mmap-file`,
  which deletes only a file it created itself.
- [ ] **Step 3: Run:** `tests/windows.sh mmap-paths-suite w32-suite
  segment-suite allocator-suite linear-hash-suite`. Expected: five `ok`.
- [ ] **Step 4: Readers during growth.** One thread reads old offsets of a
  file while another grows it 200 times by 1 MiB, three runs: no fault,
  and `*mmap-segv-retries*` stays 0. Keep it as
  `w32-readers-during-growth`, in the portable file.
- [ ] **Step 5: Linux check:** `mmap-paths-suite`. **Commit.**

### Task 7: The first store

**Files:**
- Modify: `tests/open-hygiene-tests.lisp`, `tests/coverage.lisp`,
  `tests/coverage.sh`, `tests/windows-suites.txt`, `docs/windows.md`, `docs/codebase-notes.md`, `README.md` (platforms),
  `CHANGELOG.md`

**Interfaces:**
- Consumes: everything above. Whatever else stops a store is fixed here
  if it is a file or mapping call; anything in recovery, copies or
  backup is written down for the next plan.

- [ ] **Step 1: Write the test,** portable, in `open-hygiene-tests.lisp`:
  `w32-a-store-in-an-oddly-named-folder`. In a folder named `Київ [1] x`,
  `make-graph`, commit two vertices and an edge between them,
  `close-graph`, `open-graph`: both vertices, the edge and their slots are
  there; close again.
- [ ] **Step 2: Run it, fix what stops it, run again.**
- [ ] **Step 3: By hand, once, in two processes:** the first makes a
  store, commits 1,000 vertices, closes and exits; the second opens it
  and counts 1,000. While the second has it open, a third is refused with
  `system-clock-in-use` within seconds, and the second still commits. Put
  the output on #10003. (Inside one image, `system-clock-tests.lisp`
  already tests the refusal.)
- [ ] **Step 4: Move a store across.** Make a small one on Linux, copy it,
  open it here, and the other way round. Put the result on #10003;
  a failure is the next plan's first task.
- [ ] **Step 5: `tests/windows.sh --rest`,** add what passes to the list,
  and record on #10003 what fails and why, one line a cause.
- [ ] **Step 6: Coverage.** The main suite cannot finish on Windows yet,
  so `tests/coverage.lisp` learns `COVER_SUITES`, a space-separated list:
  `run-tests` then excludes every other child of `graph-db-suite`. Run
  `tests/coverage.sh` with the listed suites here, and on Linux with the
  seven of Step 7, then `tests/coverage-report.py changed DIR
  origin/experiment` on each. A changed line that neither run took gets a
  test, or a reason in the handoff.
- [ ] **Step 7: Linux check:** the five suites of Task 5, `posix-suite`,
  `open-hygiene-suite`, and `tests/check-build-warnings.sh`.
- [ ] **Step 8: Commit, merge into `windows-port`, hand over to Kevin**
  with `git diff origin/experiment...windows-port`.

---

## Kept for the next plan

The journal's mend under its own stream, the marker for a log file that
cannot be deleted, the named delete functions, `.dirty` at close, file
names from Lisp names, the kill scripts, the sparse copy, `backup.lisp`
(spec 4.3 and 5, units 4 to 6).
