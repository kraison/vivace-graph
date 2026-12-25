# The Windows port

GH #10003. Written 2026-12-23 from Kevin's decisions of that day and from
measurements on a Windows 10 laptop (22H2, x86-64, SBCL 2.6.11, NTFS,
`windows-laptop-1`). Approved by him the same day, section 9 included. The
code is as it stood on `experiment` at f1f95b8.

## 0. Why

Programs built on the whole engine are to be available on Windows. The
engine is what stops them: it compiles and loads there, and stops at the
first file call, because `posix.lisp` calls C functions that Windows does
not have.

**Done means** that a program that uses any of the engine's systems but
`graph-db/geos` runs on Windows with SBCL, that its suites pass there, and
that Linux and macOS behave as before.

## 1. Decided

By Kevin on 2026-12-23:

1. **Everything, in phases, starting with the engine.**
2. **SBCL only.** CCL was tried on the same laptop: 2 to 42 times slower
   on work like the engine's, and a heap filled with small objects
   stalled it for 23 seconds or more before it died (#10003). Nothing
   here prevents a CCL arm later.
3. **One dedicated branch, `windows-port`,** with a small branch per unit
   merged into it. It merges into `experiment` only when the port is
   finished.

Everything else below was proposed to him and approved as a whole;
section 9 lists the choices that were pointed out.

## 2. What was measured

Each row was run in a throwaway script, not in the engine.

| What the engine needs | On Windows |
|---|---|
| a reserved window that a file grows into, its base fixed | works: 200 growths with a reader running, no fault, in every run |
| growth from a length that is no multiple of 64 KiB | works, at page steps and inside the last page; the bytes were on disk after closing |
| more window claimed right after the old one | works, and one view can span both once they are joined |
| rename over a file that is open and mapped | works with a POSIX-semantics rename; `MoveFileEx` is refused |
| rename of a file while its own handle is open | works |
| rename of a directory with a file open inside | refused; works once the file is closed |
| delete of a file the engine has open | works |
| delete of a file that is mapped | refused |
| shrinking a mapped file | refused |
| replacing or deleting a file a Lisp stream has open | refused |
| Lisp streams on a file the engine has open | work, if the engine's handle did not ask for delete access |
| `cl:rename-file` onto an existing file | works |
| a lock that a second handle in the same process respects | works; a thread waiting for one does not hold up the collector |
| sparse files, and the list of their data runs | works, in runs of 64 KiB |
| a number that names this boot | works |
| written pages after the process is killed, or dies of a full heap | all there (64 MiB, never flushed) |
| pages written through the mapping, in the list of data runs before any flush | all listed, so a sparse copy loses nothing |
| a file grown 1,000 and 8,000 times, against one mapping of the whole | flushed no slower; reads the same once the pages are in memory; under 0.1 ms a growth |
| usocket's wait on a connection (usocket 0.9.0) | misses bytes already in the stream's buffer, and never reports that the far end closed |
| two listeners on one port, with `:reuse-address t` | both allowed; refused without it, and a port just closed can still be taken again |
| a write to a connection the far end closed | the message is not "Broken pipe" |

- **OpenSSL is not needed.** The engine uses no TLS. `cl+ssl` comes in
  with Hunchentoot, which leaves it out when `:hunchentoot-no-ssl` is in
  `*features*`. With that, `graph-db`, `graph-db/spacetime`,
  `graph-db/rules`, `graph-db/gui` and `graph-db/algorithms` all load on
  Windows today.
- C's `long` is 4 bytes on Windows, so `posix.lisp`'s `:long` offsets
  would be cut at 2 GiB even where a function exists.

## 3. Approaches

**How a mapped file grows.** This is the choice that shapes the port.

- **A. Reserve a window, and add each growth to its tail.** Chosen here.
  The base never moves, as on the other hosts, so readers still take no
  lock. Existing pages are never touched, where on POSIX the whole file
  is mapped again. It needs Windows 10 version 1803 or later.
- **B. Create each file at its full window size, sparse, and map it once.**
  Less code: nothing ever grows. But the allocator, the linear hash, the
  segment and the type index all read a file's length as its capacity, a
  store would show the size of its windows and not of its files, and a
  copy by any tool that ignores sparse files would write all of it. A
  store would no longer be the same on every platform.
- **C. Read and write files without mapping them.** Works on any Windows,
  and is a second storage engine.

**Where the Windows code goes.**

- **A file of its own, behind the names the engine already calls.** Chosen
  here. Almost every caller stays as it is.
- **Arms inside `posix.lisp`.** One file, but its every function would
  hold two bodies that share nothing, and every fix to one would be a
  diff to the other.
- **A C library or Cygwin's layer.** SBCL for Windows is a native program
  and the engine ships no C.

## 4. The design

### 4.1 Files

- **`win32.lisp`** is loaded in place of `posix.lisp` when `:win32` is in
  `*features*` (the same component in `graph-db.asd`, with another
  pathname), and `win32-map.lisp` holds the mapping. They define the same
  functions and the constants their callers use, over the Windows API,
  called through CFFI as `posix.lisp` does. No C is compiled.
- A descriptor stays an integer: on Windows it is the handle's value. No
  caller looks inside one.
- Offsets and sizes are `:int64` and `:uint64`, never `:long`.
- Paths go to the wide-character calls, as native names.
- An error names the call, the path and Windows' error code.

### 4.2 Mapping

`mmap.lisp` calls `mmap` in six places, with flags that mean nothing on
Windows. Those calls, with its `munmap` and `msync`, become six
operations, each written once in `posix.lisp` from the code that is there
now, and once in `win32.lisp`:

| Operation | POSIX, as today | Windows |
|---|---|---|
| reserve a window | anonymous, no access | a placeholder (`VirtualAlloc2`), its size rounded up to 64 KiB |
| map the file at its head | `MAP_FIXED` | split the placeholder, map a view in its place (`MapViewOfFile3`) |
| grow | map the whole file again at the base | split the tail, map only the new pages |
| claim the range after the window | a hint, then compare | a placeholder at that address, joined to the tail |
| flush | `msync` | each view (`FlushViewOfFile`), then the file (`FlushFileBuffers`) |
| release | `munmap` | each view, then what is left of the placeholder |

- On Windows a mapped file has several views, one per growth. The
  operations ask Windows for them (`VirtualQuery`; 1,001 views in 3.5
  ms), so nothing keeps a list. `mapped-file` is unchanged, and so are its
  accessors: a read or a write is the same instruction.
- A view's size is the file's exact length, not rounded up: Windows
  refuses more. A growth that stays inside the last mapped page maps
  nothing.
- **Growth keeps its order:** the file is lengthened first, and a failure
  leaves the mapping as it was. That does not prove the disk has room:
  NTFS can leave the zero written at the new end a hole (measured
  2026-12-23), and all between is one on every platform. What a commit
  does on a low disk is in 4.7.
- **`linear-hash.lisp` does not change,** nor do the allocator's or the
  segment's callers of `extend-mapped-file`.
- Every file the engine maps is marked sparse when it is created. A fresh
  store is about 12 GB long and holds almost nothing.

### 4.3 Renames, deletes and open files

- `%posix-rename` replaces its target with a POSIX-semantics rename, so a
  segment's rebuild swaps its file while readers still hold the old one.
- **The engine's long-held handles do not ask for delete access** (a Lisp
  stream could then not open the file), and share everything, so that a
  rename or a delete by name still works.
- A mapped file is unmapped before it is deleted, and a store is closed
  before its directory is renamed. The code already does both where it
  was read (`segment.lisp`, `shadow-store.lisp`); each unit checks its own
  paths.
- **One place renames over a file that its own stream has open:**
  `journal-records` mends a torn journal from inside the read. The mend
  moves to after the stream is closed, on every platform.
- **A short retry.** Virus scanners and the search indexer open new files
  for a moment, and a rename or delete then fails with a sharing error. A
  rename, delete or directory removal is tried again for up to a second
  on that error alone, then signals.
- The retry needs a function to live in. Most of the engine's deletes and
  some renames are `cl:delete-file`, `cl:rename-file` and
  `uiop:delete-directory-tree`. Those on a store's files go through named
  functions, which on Linux and macOS call the same thing as today. The
  four in `linear-hash.lisp` stay: only tests call them.
- **A commit whose log file cannot be deleted.** The delete comes after
  the commit is applied, and a file left behind is replayed at the next
  open, over whatever was committed since. So a commit writes one byte
  into its log file once it is applied, through the handle it still has
  open: "applied". Recovery never replays such a file. The commit has
  succeeded, waits for nobody, and the file goes at a later commit, at the
  close or at the next open. A refused commit's file gets the same byte. A
  memory graph's journal is deleted from the oldest on, stopping at the
  first that stays, so no older file outlives a newer one.
- This replaces a marker file beside the log file, which could itself fail
  and would then have had to stop the store. It also mends a loss that
  needs no held file (#10027), on every platform.
- **`.dirty` at close:** any failed delete is reported today as "already
  gone". A marker that is still there is an error that says so.
- **A close whose flush failed keeps `.dirty`** and signals, once it is
  complete, on every platform (#10021). Today the failure is a line in the
  log and the store is marked sound.

**Names.** `%native-path` and the link calls give forward slashes on
Windows, which its file calls accept, so `backup.lisp`'s handling of a
last slash holds as it is. A vector segment's file is named after its
class and slot, and a Lisp name may hold characters that a Windows file
name may not (`< > | : * ? "` and the backslash). On Windows those, and
`%` itself, are written as `%` and two hex digits. A store moved between
platforms with such a name has that segment rebuilt from its nodes at the
first open, as any missing one is.

### 4.4 Locks

`flock` becomes `LockFileEx` on one byte far past any data, exclusive.
Windows' locks shut other readers out of the bytes they cover, and the
type registry reads the file it has locked. "Held elsewhere" is still NIL
and any other failure still signals. Windows drops a dead process's
locks.

### 4.5 The rest of what the engine asks of the system

| What | On Windows |
|---|---|
| random bytes (`utilities.lisp` reads `/dev/urandom`) | `BCryptGenRandom` |
| `boot-identity` | a digest of the machine's id and the boot number Windows keeps in the page it shares with every process; the number alone is small, and two machines could have the same |
| syncing a directory | `FlushFileBuffers` on a directory handle |
| file modes (`fchmod`) | nothing: the file inherits its folder's permissions |
| a file's data runs and allocated size | `FSCTL_QUERY_ALLOCATED_RANGES` |
| a sparse copy (`shadow-store.lisp`) | the destination is marked sparse before it is written |
| links and real paths (`backup.lisp`) | the reparse point's target; the path of an open handle |

### 4.6 Building and testing

- **The loader sets `:hunchentoot-no-ssl` on Windows,** before
  Hunchentoot is loaded. A program that wants TLS from Hunchentoot itself
  loads it first. The tests also use Drakma, which loads OpenSSL unless
  `:drakma-no-ssl` is set, so the test scripts set that. The engine does
  not: a program that uses Drakma would lose TLS by loading a graph.
- **The test scripts run in Git Bash.** They stop today because
  `CL_SOURCE_REGISTRY` is written with Unix paths and separators.
- **`tests/windows.sh`** runs every suite that has passed on Windows, each
  in an image of its own, from a list in the repository. A unit adds the
  suites it makes pass. It runs after every merge of `experiment` into
  `windows-port`, because the CI hosts cannot see a Windows break.
- A test that cannot apply on Windows is skipped there by name, with its
  reason. No test is changed to pass. The segment tests that make `mmap`
  fail do so through the operation instead, and keep what they assert.

### 4.7 A low disk

Added on 2026-12-23 with the plan for unit 4.

A store's files are full of holes, so writing to a mapped page can need
room that the disk does not have. By then the commit is durable and half
applied, and Windows raises an error at the write (its documentation; not
measured). So on Windows a commit asks first how much room the disk has
(0.03 ms of a commit's 7.8), and is refused below a limit, 256 MB unless
the program sets another, before anything is written. A replay at open
asks too. A memory graph does not: its log write fails by itself.

It lowers the risk and does not remove it, since another program can fill
the disk after the question. Linux and macOS have the same weakness and
are not changed here; that is an issue of its own.

Flushes go out in pieces of 64 MB, and an error that says NTFS's own
journal is full is waited out. That is a guess at what set off the crash
of 2026-12-23, and it costs nothing. A commit flushes no mapped file; a
close flushes every one.

## 5. Phases

Each unit is a branch off `windows-port`, with its tests, its lines in the
CHANGELOG and `docs/windows.md`, and the coverage of what it changed.
`experiment` is merged in before each unit.

### Phase 1: the engine

1. **The test runner, and loading.** The scripts run; the whole engine
   loads without OpenSSL; `tests/windows.sh` exists with the suites that
   touch no store.
2. **File calls:** `win32.lisp` but for mapping, with the posix suite.
3. **Mapping:** the six operations. Suites: mmap, segment, allocator,
   linear hash, skip list, B+ tree. **The first goal is met here: a store
   made, committed to, closed and reopened, with its data.**
4. **Commits and recovery:** transactions, the replication log, the clock,
   both registries. The acid suite, and the two kill scripts.
5. **Copies, restore and backup:** `shadow-store.lisp`,
   `system-restore.lisp`, `txn-log.lisp`, and `backup.lisp` once the work
   on it under #604 has landed. Every open already calls into
   `backup.lisp`; units 2 to 4 run it unedited.
6. **The rest of the engine:** the whole main suite, then concurrency,
   both stress suites, query, spacetime, rules and algorithms.

Finished when all of those pass on Windows, a store made on Linux opens
and reads the same on Windows and the other way round, and a store whose
process was killed in the middle of commits recovers.

### Phase 2: replication

The wire format does not change. What does, on Windows:

- **Waiting for the master.** usocket's wait there would leave a
  transaction unread in the buffer, and a slave would never notice that
  its master had gone. The engine waits on the socket itself, and looks
  in the stream's buffer first.
- **Listening** without `:reuse-address`, or two masters could share a
  port.
- **Keep-alive,** which is compiled only for Linux and macOS, with
  Windows' own option numbers.
- **A slave that drops** is recognised by the text "Broken pipe"; Windows
  words it otherwise, and it would be logged as an error.

Finished when the master and slave runs and the peer runs under `tests/`
pass with both ends on Windows, and with a Linux master and a Windows
slave; and when a slave whose master is killed reconnects.

Done on 2026-12-25 (#10011). Found on the way:

- **A host that cannot be reached** has no usocket condition on Windows, so
  a device gave up at once. Its two error numbers are tried again now.
- **A low disk (4.7)** has two more ways in: what a slave is sent and what a
  device pulls. A refused slave waits and asks its master again. A device's
  reader runs ahead of its writer, so the writer asks, and `peer-sync`
  signals.
- **A taken port:** without `:reuse-address` Windows still lets one program
  listen on every address and another on a single one. The engine asks for
  the port alone (`SO_EXCLUSIVEADDRUSE`).
- Both systems can be at either end: the runs also pass with the slave or
  the devices on Linux.

### Phase 3: REST and the GUI

- **The GUI's static files: a security fix that comes first.** Its path
  check knows only `/`. On Windows a request may name another machine
  (`\\host\share\x`), a drive or a file's hidden stream, and the file
  is looked up before the check that it is under the root. A request
  path with a backslash or a colon is refused there before any lookup.
- The listener, which must refuse a taken port as it promises:
  Hunchentoot asks for `:reuse-address` too.
- The REST suite, the GUI suite and its browser run.
- `visualize` writes to the system's temporary folder, not `/var/tmp`.
- **REST users** are written with `htpasswd` and checked with `openssl
  passwd`, two programs Windows does not have. Their paths become
  settings, and a missing one is an error that says so.

Finished when the suites pass and the workbench opens a store in a
browser on Windows.

Done on 2026-12-25 (#10012). Found on the way:

- **The static files:** more names than those with a backslash or a colon
  are no plain files: devices (`NUL`, `COM1`), wildcards, SBCL's escape
  `^`, and names that end in a dot or a space, which Windows drops.
- **The listener** asks for its port alone, as a master does (phase 2), and
  can be on an IPv6 address, which usocket cannot do there. Asking is not
  enough on a single address: Windows gives such a server the connections
  of a program that listens on every address. So the engine first tries the
  port on every address.
- **A connection that is idle** was never dropped: SBCL's streams on Windows
  keep no time limit. The server reads the socket itself now.
- **An answer sent before the request was read** (a 413, a 503) was lost:
  Windows throws away what a client has not read yet when a socket closes
  with input unread. The server reads on for two seconds at most.
- **Password files with Windows line ends** let nobody in, on any system.
- **A login that cannot be checked**, as on a Windows without `openssl`, had
  the server print the user's password and hash. It is logged without them
  now, on any system.
- **The browser run** has its server on Windows and its browser on Linux:
  node is not needed on the Windows host.

### The merge

`windows-port` merges into `experiment` when all three phases are
finished and CI is green on it for Linux and arm64. CI starts by itself
only for `experiment` and `master`, so its runs on `windows-port` are
started by hand after each push. Until the merge nothing of the port is
on `experiment`.

## 6. Needs and limits

- Windows 10 version 1803 or later, or a Server version with the same
  calls; 64-bit x86.
- **A store lives on a local NTFS volume.** A volume without sparse files
  would hold 12 GB for an empty store, so `make-graph` refuses one and
  says why. Network drives are not supported.
- Paths up to 260 characters, Windows' ordinary limit, which SBCL's own
  streams keep to.
- A commit promises on Windows what it does elsewhere: it survives the
  death of the process and not a power loss (#522).

## 7. Memory

The heap itself is the program's concern. What Windows changes, for
`docs/windows.md`:

- A full heap kills the process as on Linux, except for one large
  allocation, which signals.
- Windows counts every page of heap against RAM plus the page file, and
  SBCL dies when that runs out, however empty its heap. The machine needs
  a page file that covers the heap ceiling.
- The engine's mapped files and windows are not counted against it.

## 8. Not goals

- Any Lisp but SBCL, 32-bit Windows, and Windows on ARM.
- `graph-db/geos`, which needs a native library.
- A Windows CI runner. It may be wanted after the merge.
- Faster or slower paths on Linux and macOS: none changes there.

## 9. Choices pointed out to Kevin

Proposed in the design, approved with it on 2026-12-23:

1. Growth adds to the tail (3, A), and not one full-size sparse file (B).
2. OpenSSL is left out and not installed.
3. A volume without sparse files is refused, and not only warned about.
4. A rename or delete that meets another program's hold is retried for up
   to a second.
5. A commit that cannot delete its log file marks it and succeeds (since
   the plan for unit 4: marks it inside the file, on every commit), and
   recovery passes over a marked one. This is the one change to recovery,
   and it is on every platform.
6. `htpasswd` and `openssl` stay outside programs, and are not rewritten
   in Lisp.
7. GEOS stays out.

Proposed with the plan for unit 4, approved with it on 2026-12-23:

8. A commit is refused on Windows while the disk has less than 256 MB.
9. A close that could not save everything signals an error, on every
   platform, and leaves the store marked as not closed cleanly.

Needed from him during the work, each asked for when it comes up:

- **Before unit 1:** installing the test libraries from Quicklisp on the
  laptop (FiveAM, Drakma and what they need).
- **At the end of unit 4:** one command as administrator, to attach a 3
  GB virtual disk that can be filled.
- **At unit 6:** perhaps a larger page file. Not needed: every suite and
  test system in `tests/windows-suites.txt` passes with a 2 GB heap on the
  laptop's 8 GB of RAM (2026-12-25).
- **At the end of each phase:** pushing `windows-port`, so that CI checks
  Linux and arm64. Of this repository's branches only `experiment` and
  `master` are published.

## 10. Left to the builder

- The names of the operations.
- The order of suites inside a unit.
- Which tests are skipped on Windows, each with its reason in the list.

## 11. Not known yet

- What the port costs in speed. The perf suite runs on the laptop at the
  end of phase 1, to record a baseline; there is nothing to compare it
  with.
- How long another program holds a new file on a busy machine. The retry
  of a second is a guess until the suites have run.
- What a power loss leaves. Not tested on any platform by this port.
