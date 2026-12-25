# Copies, restore, compaction and backup on Windows: implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** approved by Kevin and carried out on 2026-12-24, with all five
choices, and merged into `windows-port`. What was decided on the way, the
results and what is left open are on #10009.

**Goal:** On Windows a store can be copied, swapped, restored to an earlier
generation, compacted and backed up as on Linux, without filling the disk,
deleting anything outside the store, or losing the store's place when
another program holds a file (#10009; phase 1, unit 5).

**Architecture:** The four files keep their logic. What they ask of the
system goes through named functions that both platform files have: a file
that may have holes, a tree delete that stops at links, a rename that waits
for a folder in use. Two rules are mended for every platform: a swap whose
second rename fails puts the old store back, and a close that could only
not delete its `.dirty` marker gets a second chance before the caller stops.

**Tech stack:** Common Lisp (SBCL 2.6.11), CFFI, FiveAM, Bash.

**Spec:** `docs/superpowers/specs/2026-12-23-windows-port-design.md`, 4.3,
4.5, 4.6 and 5 unit 5; the comments of #10009.

## What was measured first (Windows, 2026-12-24)

- **A copy loses every hole.** 256 MB with 0.3 MB of data: 1.2 s and 256 MB
  on disk. Marking the destination sparse is not enough, because
  `:if-exists :supersede` makes a new file. Marked, and opened with
  `:overwrite`: 2 ms and 0.3 MB. A whole new store: 0.27 s, 1.8 MB of 12 GB.
- **Deleting a shadow can delete what is outside it.**
  `uiop:delete-directory-tree` on a tree with a junction in it deleted the
  file in the folder the junction points to.
- **A folder with an open file inside cannot be renamed:** error 5, at once.
  The rename waits on error 32 only. Waiting on both, it went through 0.3 s
  after the file was let go.
- **A mapped file cannot be deleted** (error 5) until it is unmapped.
- **A folder named `a^b` cannot be compacted or migrated:** its native name
  is read as a Lisp name, and `ab` is not there.
- **A class whose name holds `<`, with a vector-indexed slot, makes a store
  that never opens again.** The commit signals error 123, the nodes stay,
  and so does the error at every open. With `:` in the name nothing
  signals: the vectors go into a hidden stream of a file called `vseg-odd`.
- **Compacting a nearly empty device takes 17.7 s and 2 GB,** 17.1 s of it
  in `uiop:copy-file` of two sparse files. That copy loses holes on Linux
  too (#10066).
- **With trial fixes in a scratch image:** `system-restore-suite` passes
  (154 checks, 51 s). `detach-suite` passes (196 checks, 49 s) without
  `killed-loader-leaves-live-byte-identical`, which keeps its "killed"
  loader's files mapped in the same process; what follows it then fails
  too. `peer-compact-suite` passes 121 of 130 checks in 29 s. The other 9
  are the tests' own: calls of `chmod` and `unlink`, a `*` in a folder's
  name, and a clean-up that stops at a dangling link.
- **Reading an open store from outside fills the disk.** Another program
  that read 128 MB of a mapped file's holes made it take 128 MB, until the
  file was closed. The engine's own scans do not: 2.8 MB of 12 GB before and
  after a scan of every node and edge. Nothing here mends that;
  `docs/windows.md` will say it.

## Choices to check

These are proposals of this plan, not decisions made before it.

1. **A rename of a folder waits up to ten seconds,** a file's still one. A
   store just copied is what a virus scanner reads next, and a swap is a
   pause of seconds anyway. The cost: a folder nobody may rename is refused
   after ten seconds instead of at once.
2. **A swap whose second rename fails puts the old store back,** on every
   platform. Today the live store stays under its `-retired-` name and
   needs `repair-interrupted-swap` by hand. On Linux only a crash between
   the renames got there; on Windows a held file does.
3. **When only the `.dirty` marker is left** after a complete close, the
   caller tries for ten seconds more to delete it. If it still cannot,
   `detach-store` returns its handle with a warning, since the store is
   closed and saved. The others (shadow, swap, restore, migration,
   compaction) stop there with the error as it is now: the next thing they
   do is open or move that folder. Lost writes stop all of them at once.
4. **Segment file names on Windows** write `/`, `[`, `]`, `^` and control
   characters as `%` and two hex digits too, besides the characters the
   design lists. Lisp reads those three as wildcards or escapes.
5. **#10066 is one commit that applies to `experiment` by itself.** Taking
   it there before the port is finished is a separate decision.

**Not in this unit:** two classes that share a segment file because of the
hyphens in their names (#10067, every platform); the vector segments' part
of a commit (#10021).

## Global constraints

- Lisp: spaces only, 80 columns at most, terse comments that point at the
  spec or an issue.
- Public repository: no host names, and no private project is named, in
  code, docs, commit messages or issues.
- **What changes on Linux and macOS is only this:** the peer sidecars are
  copied with their holes (Task 2); a tree delete removes a link given as
  the tree itself, and not what it points to (Task 3); choices 2 and 3
  (Tasks 4 and 8); a store in a folder with `[` or `*` in its name can be
  renamed (Task 5).
- The two gates on deletes stay: `%shadow-suffix-p` for `discard-shadow`,
  `%retired-suffix-p` for `%delete-generation`. Each is checked before
  anything is touched.
- An error names the file and the cause, and says where the store is.
- A test that swaps a function in does it with `unwind-protect`, and the
  function is declaimed `notinline`.
- No assertion is changed to pass. A test helper may have a Windows arm; the
  tests' bodies stay as they are, but for the one named in Task 1.
- FiveAM names share one package: grep `tests/` before naming a test.
- On Windows one image that maps files runs at a time, and stops when less
  than 25 GB of the disk is free.
- One branch off `windows-port`: `copies-10009`. `origin/experiment` is
  merged into `windows-port` first. Nothing is pushed.
- Every commit that changes source changes a doc: the CHANGELOG under
  "Unreleased", and `docs/windows.md` where it says otherwise today.

"Linux check: SUITES" means what it does in
`2026-12-23-windows-first-store.md`, "The Linux check". "Run: SUITE" means
`tests/windows.sh SUITE` on Windows.

## Review focus

1. **A program holds a file of the live store for longer than ten seconds
   during a swap.** The swap signals, the old store is back in service
   under its own name, and the shadow is still whole. Task 4.
2. **The shadow's folder is itself a link,** or holds one to a folder
   elsewhere. Only the link goes. Task 3.
3. **The store's path is so long that its shadow's passes 260 characters.**
   The copy signals and the live store is back in service. Task 1.
4. **Two classes named `a<b` and `a%3Cb`.** Each has a segment file of its
   own. Task 6.
5. **The marker is held when a store is detached.** The caller gets its
   handle, with a warning; the lease in the journal is not orphaned. Task 8.

## Files

| File | What changes |
|---|---|
| `posix.lisp`, `win32.lisp` | `%create-sparse-file`, `%file-name-part`; the rename's names and wait |
| `shadow-store.lisp` | the copy, `discard-shadow`, the swap's put-back |
| `system-restore.lisp` | `%delete-generation`, its renames, its close |
| `backup.lisp` | `%delete-store-tree`; its deletes and copies |
| `txn-log.lisp` | its deletes and rename |
| `graph.lisp` | `%close-and-clear-marker`; `:migrate`'s close; a rename |
| `transactions.lisp` | `%segment-file`, `detach-store`, a rename |
| `peer-streaming.lisp` | `%compact-disk-device`'s close |
| `memory-graph.lisp`, `peer-disclosure.lisp`, `peer-merge.lisp`, `segment.lisp`, `system-clock.lisp` | one rename each |
| `globals.lisp`, `conditions.lisp`, `package.lisp` | `*folder-wait*`, `dirty-marker-left-warning` |
| `tests/store-files-tests.lisp` | new: `store-files-suite` |
| `tests/detach-tests.lisp`, `tests/peer-compact-tests.lisp`, `tests/suite.lisp` | Windows arms of helpers |
| `tests/windows.sh`, `tests/windows-suites.txt` | the three suites |

---

### Task 1: A copy that keeps its holes

**Files:** `posix.lisp`, `win32.lisp`, `shadow-store.lisp:37`; create
`tests/store-files-tests.lisp` (suite `store-files-suite`, in
`graph-db.asd` after `peer-compact-tests`: it uses the
macros of that file, `detach-tests` and `system-restore-tests`); `tests/detach-tests.lisp`,
`tests/suite.lisp`.

**Interfaces:**
- Produces: `(%create-sparse-file path) => path`: an empty file at the
  pathname PATH that may have holes, replacing what is there. On POSIX an
  ordinary create; on Windows `%posix-open` with create and truncate, then
  `%mark-sparse`.
- `%copy-file-sparse` and `%copy-directory-tree` keep their signatures.

- [ ] **Step 1: Write the failing tests** in `store-files-suite`:
  - `a-copied-file-keeps-its-holes`: a 64 MB file with 4 KB at 0 and at
    32 MB. The copy has the same octets there, `(= 67108864 length)`, and
    `(< (%posix-allocated-size copy) 1048576)`. Again onto a file that is
    there already, longer and full of ones: same three checks.
  - `a-copied-store-takes-the-room-of-its-data`: a new store with ten
    nodes, closed, copied with `%copy-directory-tree`: under 50 MB on disk;
    the copy opens and has ten nodes.
  - `a-shadow-with-too-long-a-path-leaves-the-store-in-service` (Windows
    only): the store's folder is named so that its own longest path has 255
    characters. `shadow-store` signals; `lookup-graph` gives an open graph
    that takes a commit. If the copy works there after all, assert that
    instead and correct `docs/windows.md`'s 260.
- [ ] **Step 2: Run: `store-files-suite`.** Expected: the first two fail on
  the size on disk.
- [ ] **Step 3: Implement** `%create-sparse-file` in both files, and in
  `%copy-file-sparse` call it before the output is opened with
  `:if-exists :overwrite`.
- [ ] **Step 4: Windows arms in `tests/detach-tests.lisp`:**
  - `%file-real-bytes`: `%posix-allocated-size`.
  - `%file-sha256`: a digest, through Ironclad, of the length and of each
    64 KB block in the data runs that is not all zero, with its offset. It
    never reads a hole: that would fill the disk while the store is open.
  - `copy-directory-tree-relativizes-through-a-symlinked-root`: its link is
    made with `%make-directory-link`.
  - The one test body that changes:
    `killed-loader-leaves-live-byte-identical` opens its loader through
    `(%open-to-be-killed function) => (values graph kill)`. KILL does
    nothing on Linux; on Windows it unmaps, unflushed, every file that
    FUNCTION mapped, as the death of a process does. The test calls it
    where its comment says "kill the loader". No assertion changes.
- [ ] **Step 5: Run: `store-files-suite`, `detach-suite`,
  `system-restore-suite`.** Expected: all pass, about 50 s each for the
  last two, and the free space is back afterwards.
- [ ] **Step 6: Remove `FILLS_THE_DISK`** from `tests/windows.sh`; add the
  three suites to `tests/windows-suites.txt`.
- [ ] **Step 7: Linux check:** the same three. **Commit**
  (`copies of a store keep their holes on Windows (#10009)`).

### Task 2: A peer store's sidecars keep theirs (#10066)

**Files:** `backup.lisp:390`, `:555`; `tests/store-files-tests.lisp`.

- [ ] **Step 1: Write the failing test**
  `a-migrated-peer-store-takes-the-room-of-its-data`: a peer device with
  one shipped node (as `pv-ship` makes it), closed and given to
  `migrate-graph`. For `applied-ops/table.dat` and
  `applied-ops/overflow.dat` in the new store:
  `(< (%posix-allocated-size new) (* 2 1048576))`, and the same length and
  data as the old one's. An op applied before is still known to the new
  store (`applied-ops` holds its key).
- [ ] **Step 2: Run it.** Expected: fails with 1,000 MB, on Linux too.
- [ ] **Step 3: Implement:** `%copy-file-sparse` in place of both
  `uiop:copy-file` calls.
- [ ] **Step 4: Run it again,** and time one `compact-device`. Expected:
  passes; the compaction takes 1 to 2 s, from 17.7.
- [ ] **Step 5: Linux check:** `store-files-suite`, `peer-compact-suite`,
  `store-migration-suite`. **Commit** by itself, so that it applies to
  `experiment` (`peer sidecars are copied with their holes (#10066)`).

### Task 3: Deletes that stop at links, and wait

**Files:** `backup.lisp` (beside `%delete-contents`), `shadow-store.lisp`
(528, 640), `system-restore.lisp:250`, `txn-log.lisp` (23, 85, 88, 181),
`backup.lisp` (557, 563, 760, 763); `tests/store-files-tests.lisp`,
`tests/posix-tests.lisp:549`.

**Interfaces:**
- Produces: `(%delete-store-tree directory) => boolean`: deletes the
  directory at the pathname DIRECTORY and all in it, never through a link;
  a link given as DIRECTORY is itself removed. NIL when nothing is there.
  Built on `%delete-contents`, `%posix-rmdir` and `%posix-unlink`. The
  caller has checked that DIRECTORY may go.

- [ ] **Step 1: Write the failing tests:**
  - `discarding-a-shadow-leaves-what-its-links-reach`: a `-shadow` folder
    that holds a directory link (on Windows also a junction, made as in
    `w32-a-junction-is-a-link`), a dangling link and a `.dirty`; the link's
    target holds `keep.txt`. After `discard-shadow`: `keep.txt` is there
    with its text, the shadow is gone.
  - `a-shadow-that-is-a-link-loses-only-the-link`: the `-shadow` path is a
    link to a folder with `keep.txt`. After `discard-shadow` the link is
    gone, `keep.txt` is not.
  - `deleting-a-generation-leaves-what-its-links-reach`: the same through
    `prune-retired-generations`.
  - `a-shadow-with-a-file-in-use-is-discarded-once-it-is-free` (Windows):
    `%w32-hold` on one of its files, let go after 0.3 s.
  - In `store-deletes-go-through-one-function`: take `backup`,
    `shadow-store`, `system-restore` and `txn-log` off the list of
    exceptions, and have `%plain-delete-lines` look for `uiop:copy-file`
    too.
- [ ] **Step 2: Run: `store-files-suite`, `posix-suite`.** Expected: on
  Windows the junction's `keep.txt` is gone, and the last test names the
  lines above.
- [ ] **Step 3: Implement.** `discard-shadow` and `%delete-generation`
  check their gate, signal as today when it refuses, then call
  `%delete-store-tree`. The single deletes become `%delete-file`, inside
  the `ignore-errors` that some have. `rename-file` in `snapshot` becomes
  `%posix-rename`.
- [ ] **Step 4: Run both suites again, and `detach-suite`,
  `system-restore-suite`, `backup-suite`.** Expected: all pass, with
  `discard-shadow-refuses-non-shadow-paths` unchanged.
- [ ] **Step 5: Linux check:** the same five. **Commit**
  (`shadows and old generations are deleted without following links
  (#10009)`).

### Task 4: A folder in use, and a swap that fails half way

**Files:** `globals.lisp`, `win32.lisp:100` and `:343`,
`shadow-store.lisp:497`;
`tests/win32-tests.lisp`, `tests/store-files-tests.lisp`.

**Interfaces:**
- `%call-retrying` gains `(seconds 1)`.
- Produces: `*folder-wait*`, 10, in `globals.lisp` (which `posix` in
  `graph-db.asd` then depends on): the seconds a rename of a folder waits
  for what is open in it. `%posix-rename` of a directory, not of a link, waits
  that long on errors 32 and 5; of a file, one second on 32, as today.

- [ ] **Step 1: Write the failing tests:**
  - `w32-a-folder-rename-waits-for-a-file-in-use`: `%w32-hold` on a file in
    it, let go after 0.3 s: the rename succeeds, and took 0.2 s or more.
  - `w32-a-folder-rename-gives-up`: with `*folder-wait*` 1 and the file held
    throughout: a `win32-error` with code 5 that names both folders, after
    0.9 to 3 s; both folders are as they were.
  - `w32-a-file-rename-does-not-wait-on-a-refusal`: error 5 on a file
    signals within 0.5 s.
  - `a-swap-whose-second-rename-fails-puts-the-old-store-back`, on every
    platform, with `with-posix-rename-failing-when` on the rename of the
    shadow: `swap-in-shadow` signals the injected error itself, not
    `shadow-recovery-failed`; `lookup-graph` gives the old store with its
    nodes, and it takes a commit; no `-retired-` folder is left; the shadow
    is there and a second `swap-in-shadow` succeeds.
  - `w32-a-swap-with-a-file-in-use-changes-nothing`: with `*folder-wait*` 1
    and a file of the closed store held from the start: `swap-in-shadow`
    signals code 5, the store serves under its own name, the shadow is
    whole.
- [ ] **Step 2: Run: `w32-suite`, `store-files-suite`.** Expected: the
  first fails at once with code 5; the put-back test signals
  `shadow-recovery-failed`.
- [ ] **Step 3: Implement.** In `%swap-in-shadow-1` a failure of the second
  rename renames the first back, then goes on. When that fails too, the
  error that reaches the caller names the `-retired-` folder and
  `repair-interrupted-swap`. Correct the docstrings of both functions,
  which say this case is not recovered.
- [ ] **Step 4: Run both again, with `detach-suite` and
  `system-restore-suite`.** Expected: all pass.
- [ ] **Step 5: Linux check:** `store-files-suite`, `detach-suite`,
  `system-restore-suite`. **Commit** (`a swap that cannot finish puts the
  old store back; folder renames wait on Windows (#10009)`).

### Task 5: Names as the system has them

**Files:** `posix.lisp:266`, `win32.lisp:343`, and the callers:
`graph.lisp:55`, `memory-graph.lisp:962`, `peer-disclosure.lisp:53`,
`peer-merge.lisp:262`, `segment.lisp:764`, `system-clock.lisp:238`,
`transactions.lisp:3074`, `backup.lisp:636`, `txn-log.lisp:85`,
`shadow-store.lisp:519`, `system-restore.lisp` (467, 704, 707, 718, 759,
762); `tests/store-files-tests.lisp`.

**Interfaces:**
- `%posix-rename` takes native names on both platforms: a string as it is,
  a pathname natively, as `%native-path` reads them. Today a string is a
  Lisp name on Windows and a native one on Linux.
- A caller that has a Lisp namestring passes `(%native-path (pathname x))`,
  a string, because tests that stand in for the function search it. The
  shadow and restore code passes
  `(%directory-namestring-bare (uiop:ensure-directory-pathname x))`; what
  it writes in the journal stays as it is.

- [ ] **Step 1: Write the failing test**
  `every-move-of-a-store-works-in-an-oddly-named-folder`: a store in a
  folder named `a^b [1]`, under a folder named `Тест`. In order: commit;
  `snapshot`; close and open; `shadow-store`, a commit in the shadow, close,
  `swap-in-shadow`; a restore to the generation before; and for a peer
  device in a second such folder `compact-device` and an open. After each
  the nodes are there, and the parent folder holds only the names expected:
  none without the `^`.
- [ ] **Step 2: Run it.** Expected: fails with error 2 at the compaction.
  Write down what else fails, on Linux too.
- [ ] **Step 3: Implement,** and fix what else step 2 showed. Then read
  every line that `git grep -n posix-rename -- '*.lisp'` gives, and note
  what each passes.
- [ ] **Step 4: Run: `store-files-suite`, `w32-suite`, `posix-suite`,
  `detach-suite`, `system-restore-suite`, `reopen-suite`,
  `memory-graph-suite`, `peer-recovery-suite`.** Expected: all pass.
- [ ] **Step 5: Linux check:** the same without `w32-suite`. **Commit**
  (`renames take native names on every platform (#10009)`).

### Task 6: Vector segments of classes with odd names

**Files:** `posix.lisp`, `win32.lisp`, `transactions.lisp:1719`;
`tests/store-files-tests.lisp`.

**Interfaces:**
- Produces: `(%file-name-part string) => string`. On POSIX STRING itself.
  On Windows each of `< > | : * ? " \ / [ ] ^ %` and each character below
  32 becomes `%` and two upper-case hex digits. `%segment-file` applies it
  to the class's and the slot's name, after `string-downcase`.

- [ ] **Step 1: Write the failing tests:**
  - `w32-file-name-parts`: `a<b` gives `a%3Cb`, `a%3Cb` gives `a%253Cb`,
    `a:b` gives `a%3Ab`, `price-usd` and `цена` give themselves.
  - `vectors-of-classes-with-odd-names`: on Windows the classes `odd<name`,
    `odd%3Cname` and `odd:name`, elsewhere `odd<name` and `odd:name`, each
    with a vector-indexed slot and one node. Three files, or two, begin
    with `vseg-`; `vector-search` on each class returns its own node, also
    after a close and an open, and after its segment file was deleted while
    the store was closed, as when a store arrives from Linux without it.
- [ ] **Step 2: Run: `store-files-suite`.** Expected: error 123 at the
  first commit.
- [ ] **Step 3: Implement. Step 4: Run it again, with `segment-suite` and
  `segment-integration-suite`.** Expected: all pass.
- [ ] **Step 5: Linux check:** the same three; the names on Linux are
  exactly those of today. **Commit** (`vector segments of classes with
  names Windows refuses (#10009)`).

### Task 7: Compaction's own tests

**Files:** `tests/peer-compact-tests.lisp`, `tests/suite.lisp`.

Only helpers get Windows arms:

- `with-temp-directory` deletes with `%delete-store-tree` on Windows, where
  UIOP follows junctions and stops at a dangling link.
- `pcd-data-extents`: `%posix-data-extents` on Windows. Without it each
  scan reads 12 GB.
- `pcd-link`: `%make-directory-link`; the `unlink` at 381:
  `%posix-unlink`.
- `pcd-chmod` on Windows holds instead: mode `#o500` on a folder is
  `%w32-hold` on a file in it, shared for reading; `#o000` is the same on
  its marker file, shared with nobody; `#o700` lets go. `geteuid` is asked
  through a helper that says "not root" there.
- `a-link-to-a-name-with-wildcard-characters-opens` takes its folder's name
  from a variable: `a*[1]`, on Windows `a^[1]`.

- [ ] **Step 1: Make the arms. Step 2: Run: `peer-compact-suite`.**
  Expected: all 130 checks or more, in about 30 s. A failure that is the
  engine's gets its own test and fix here.
- [ ] **Step 3: Add the suite to `tests/windows-suites.txt`. Linux check:**
  `peer-compact-suite`, with the same number of checks as before.
  **Commit** (`tests: the compaction suite runs on Windows (#10009)`).

### Task 8: A close that left only its marker

**Files:** `graph.lisp` (beside `close-graph :around`; 1543),
`conditions.lisp`, `package.lisp`, `transactions.lisp:4537`,
`shadow-store.lisp` (273, 608), `system-restore.lisp:679`,
`backup.lisp:511`, `peer-streaming.lisp:1798`;
`tests/store-files-tests.lisp`.

**Interfaces:**
- Produces: `(%close-and-clear-marker graph &key (snapshot-p t))`:
  `close-graph`, for a caller that goes on with the closed store's files.
  On `dirty-marker-left-error` it tries to delete the marker for up to
  `*folder-wait*` seconds more, then signals that same error.
  `close-lost-writes-error` goes through at once.
- Produces: `dirty-marker-left-warning`, exported, with the readers
  `dirty-marker-left-location` and `-cause`.

- [ ] **Step 1: Write the failing tests,** on every platform, with
  `%delete-file` swapped so that it refuses the marker for a time or always
  (`*folder-wait*` 1):
  - `a-marker-that-goes-late-stops-nothing`: refused for 0.3 s after the
    close gave up. `detach-store`, `shadow-store`, `swap-in-shadow`, a
    restore, `migrate-graph`, `open-graph :if-migration-pending :migrate`
    and `compact-device` each finish as if nothing had happened, without a
    warning.
  - `detaching-with-the-marker-left-returns-the-handle`: always refused.
    `detach-store` returns a `store-detachment` with the journaled lease,
    and signals the warning once. When the marker is deleted by hand,
    `reattach-store` succeeds and all nodes are there.
  - `the-others-stop-with-the-store-in-place`: always refused. Each of the
    other six signals `dirty-marker-left-error`; no folder was renamed and
    no copy made; after the marker is deleted the store opens with all its
    nodes.
  - `lost-writes-stop-every-one-of-them`: `%map-flush` returns -1. All
    seven signal `close-lost-writes-error`, within a second; no folder was
    renamed, nothing copied, and `.dirty` is there.
- [ ] **Step 2: Run: `store-files-suite`.** Expected: the first two fail
  with `dirty-marker-left-error`.
- [ ] **Step 3: Implement. Step 4: Run it again, with
  `open-hygiene-suite`, `detach-suite`, `system-restore-suite`,
  `store-migration-suite`, `peer-compact-suite`.** Expected: all pass.
- [ ] **Step 5: Linux check:** the same six. **Commit** (`a close that left
  only its marker does not strand a detach, swap or restore (#10009)`).

### Task 9: The whole of it

- [ ] **Step 1: Docs.** `docs/windows.md`: the first paragraph (copies,
  restore and backup work; what still does not, #10010 to #10012); renames
  and deletes of folders; the "Do not run `detach-suite`" bullet goes; the
  two bullets that begin "A commit does not wait" become one; new: "Keep
  the store's folder out of virus scans and file backups while it is open.
  A program that reads its files whole makes them take their full 12 GB
  until the store is closed; back up a copy made with `shadow-store`, or a
  snapshot." The manual's section on shadows: what a swap does when its
  second rename fails. `docs/architecture.md` if a figure says otherwise.
- [ ] **Step 2: On Windows** `tests/windows.sh`: every suite in the list,
  now with `store-files-suite`, `detach-suite`, `system-restore-suite` and
  `peer-compact-suite`.
- [ ] **Step 3: A real kill,** once each on Windows, with a script in a
  scratch folder: a process ended by `TerminateProcess` between the two
  renames of a swap, between those of a compaction, and half way through a
  copy. After the first `repair-interrupted-swap`, after the second the
  next open, after the third a new `shadow-store` gives the whole store
  back. The results go on #10009.
- [ ] **Step 4: Linux check:** `store-files-suite`, `detach-suite`,
  `system-restore-suite`, `peer-compact-suite`, `peer-recovery-suite`,
  `backup-suite`, `store-migration-suite`, `memory-graph-suite`,
  `open-hygiene-suite`, `reopen-suite`, `segment-suite`,
  `segment-integration-suite`, `system-clock-suite`, `posix-suite`,
  `graph-db/acid-test`, `tests/check-build-warnings.sh`.
- [ ] **Step 5: Coverage** of the changed lines on both systems
  (`tests/coverage.sh`, `tests/coverage-report.py changed`). Each line no
  test ran gets a test or a reason. For each fix, take it out and watch its
  test fail.
- [ ] **Step 6: One fresh reviewer** of the whole branch, with this plan,
  the spec and the review focus. One pass of fixes, each with a test that
  failed first.
- [ ] **Step 7: Merge into `windows-port`,** close #10009, update #10003
  and #10066. Pushing waits for Kevin's word.
