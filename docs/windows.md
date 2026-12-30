# vivace-graph on Windows

With SBCL only (#10003), and new: **keep a backup elsewhere of anything that
matters.** The engine works there, with its queries, rules, algorithms and
spacetime layer, and their tests pass (#10010). A store can be made,
committed to, closed and opened again, by one process after another. A
killed process loses no commit it had reported as done: the next open
recovers them. Copies of a store, swaps, restore, compaction and backup work
(#10009). A store can be moved to Linux and back. Replication works, between
Windows hosts and with Linux at either end (#10011), and so do REST and the
GUI (#10012).
The design is `docs/superpowers/specs/2026-12-23-windows-port-design.md`.

## What it needs

- 64-bit Windows 10 version 1803 or later, or a Server version with the
  same calls, and SBCL. No other Lisp is supported there.
- Quicklisp. No C compiler and no OpenSSL.
- For `graph-db/algorithms-io`, which reads GML and Pajek files, two more
  small libraries from Quicklisp, as on any system: `cl-yacc` and
  `parse-number`. It reads files with Windows line ends too. `visualize`
  with `:render` draws with Graphviz (tried with 16.1.3): `dot.exe` and
  the others have to be on the `PATH`. The folder may have any name; the
  file's own name has to be in the system's code page (#10113).
- **A local NTFS disk for the store.** A new store is about 12 GB long
  and holds almost nothing, which only works where files can be sparse.
  Network drives are not supported. `make-graph` refuses a disk without
  sparse files.
- Paths may be longer than 260 characters.
- The optional `graph-db/geos` looks for `geos_c.dll`, `libgeos_c.dll` or
  `libgeos_c-1.dll` as Windows does for any library, on the `PATH` for
  instance, or in `cffi:*foreign-library-directories*`; it adds no folder
  of its own there (#10108). Tried with conda-forge's GEOS 3.15.1
  (2026-12-30), its `Library\bin` on the `PATH`: its suite passes but for
  one test, where that version answers otherwise than older ones (#10111).
  **It needs Microsoft's C++ runtime at least as new as the one it was built
  with,** and takes `msvcp140.dll` from Windows' own folder whatever the
  `PATH` says: install the current Visual C++ Redistributable. With an
  older one GEOS faults in most calls; loading it finds that out, logs it
  and goes on as without a GEOS.
  Without one a test of two shapes is coarser, or signals
  `geos-required-for-operation`, as on any system.

## Moving a store

- To move a store from or to another system, copy its folder and its system
  directory while no process has it open, with a tool that keeps holes.
  Most do not on Windows, and the copy then takes the store's whole 12 GB;
  it still works. In Git Bash, `tar -S` packs the holes, and its `tar` and
  Windows' own both leave them when they unpack such an archive. Windows'
  own spoils a path with letters outside the system's code page: start it in
  the folder, with the archive on its standard input.
- It need not have been closed. Open a store whose process ended with it
  open with `:if-not-closed :recover`, as on one system. A commit that was
  half way through its writes is then finished.
- A snapshot replays on the other system too.
- Tested in both directions between Linux and Windows on x86-64
  (`store-exchange-suite`).

## Files

- Files take the permissions of their folder; there is no file mode.
- Windows refuses to rename or delete a file that a program holds
  without sharing deletes, as virus scanners and backup tools may for a
  moment. A rename or a delete waits for up to a second, then signals
  a `win32-error` with code 32.
- A directory cannot be renamed while any file in it is open. Swapping a
  shadow in, restoring and replacing a store rename directories: each
  waits up to `graph-db::*folder-wait*` seconds, 10, then signals a
  `win32-error` with code 5. The store is then as it was; only a
  compaction stopped between its two renames is finished by the next
  open.
- What closes a store and goes on with its files (a shadow, a swap, a
  restore, a migration, a compaction) waits as long for a held `.dirty`
  marker, then signals `dirty-marker-left-error`; `detach-store` warns and
  returns its handle. Delete the marker by hand and go on.
- A copy of a store, a shadow or `:migration-backup`, needs an NTFS disk
  too: one without sparse files is refused.
- **Keep the store's folder out of virus scans and file backups while it
  is open.** A program that reads its files whole makes them take their
  full 12 GB until the store is closed. Back up a copy made with
  `shadow-store`, or a snapshot.
- **The commit log of a store on disk** (`tx/log-*.vgl`, #10077; a
  master's, a slave's, a hub's and a device's too, #10078) is flushed
  with `FlushFileBuffers`, which also has the disk empty its write cache:
  leave "Turn off Windows write-cache buffer flushing" in the disk's
  properties unticked. A flush that fails is not tried again: the store
  stops, as on Linux. With `:durability :relaxed` the store's thread
  flushes about every 16 ms, not every `*log-flush-interval*` of 5: that
  is how finely Windows measures a wait. A log file that another program
  holds is waited for, up to a second for each time it is opened, by an
  open of the store and by the commit that begins a new file. That commit
  is then refused with `log-append-error`, and the next one tries again;
  other commits wait meanwhile. An old log file that is held stays, and a
  later open or close deletes it (#10091). A transaction whose record is
  longer than 1 GiB is refused with `log-append-error`. The file that
  is appended to is longer than its records, by zeros (#10090). It is
  cut back when a new file is begun and at a close, and a cut waits up
  to a second for a program that has the file mapped; a cut that fails
  then is logged and the file keeps its zeros. After such a cut, or a
  kill, the next open cuts the last file; it waits as long, and signals
  when it cannot (tried with the file held mapped, 2026-12-28).
- **A memory graph's image that another program holds** (`graph.img`) is
  waited for, up to a second. A checkpoint then signals a `win32-error`
  with code 32, and the graph goes on. A close goes through without a new
  image and logs a warning: the next open reads the old one and the
  commit log (#10107).
- A master's session, a hub's pull and a device's push read the log's
  files while it is appended to, through a handle of their own.
- An engine before the commit log wrote a file for each commit, and a
  store it left may hold some, on disk or in memory. No store of this
  engine writes one, a memory graph neither since #10079 (run on
  Windows at 039774a, 2026-12-29: its checkpoint renames an image and
  deletes segments beside open handles). A log deletes segments while
  the store runs since #10080, from a thread of its own; one that
  another program holds open stays, with every later one, and goes the
  next time (`%retire-one`); so does an older engine's replication log
  at an open. Tried on Windows at 4010a33, 2026-12-30, with files
  really held, while a store ran, at a close, at an open and at a
  memory hub's checkpoint: none failed or waited, and what was held
  went once it was let go. A replication log held without sharing
  even reads stops the retirement meanwhile, with an error logged at
  each try (#10110). The tests still make stores
  that do (`*commits-to-files-p*`). There a commit does not wait for a
  program that holds its
  file, a virus scanner for instance: it marks the file as applied, logs a
  warning and goes on. Nothing replays a marked file, and a later commit,
  the close or the next open deletes it (#10027). If it can neither mark
  nor delete it, the next commit is refused with
  `older-transaction-unsettled-error` until the file is free (#10029).
- An open that has such files to replay must be able to mark them. One
  whose file a program lets nobody write to, for longer than a second,
  is not applied: the open signals a `win32-error` with code 32 that names
  the file, and the next open replays it.
- A mapped file cannot be deleted or replaced by an ordinary delete, nor
  cut shorter. Close the graph first.
- A flush hands a mapped file over in pieces of 64 MB. While Windows is
  writing the same pages, or NTFS's own journal is full, it tries again
  for up to a second.
- A junction counts as a link, as a symbolic link does: what deletes a
  directory of the store's removes it and leaves its target alone.
- A commit is refused with `disk-room-low-error`, with nothing changed,
  while the store's disk has less free than 256 MB
  (`*minimum-disk-room*`; NIL turns the check off) and twice the
  transaction's size. So is an open that has transactions to replay.
  Reading goes on. Free some space and try again: nothing needs repair. A
  bulk load that writes no log is asked for the 256 MB alone, so keep its
  transactions under 100 MB, or more room free.
- A slave asks the same before it applies a transaction, and a device
  before each thing it pulls. The slave writes nothing, waits and asks its
  master again, so it needs only the room. The device's `peer-sync` signals the error;
  sync again once there is room.
- **Still, do not let the disk fill.** A store's holes take no room until
  they are written, so another program can fill the disk under a commit.
  Tried on a full 3 GB disk, 2026-12-24, before the commit log:
  - A commit that finds no room for its log file signals error 112 and
    changes nothing. With the commit log that is a `log-append-error`.
  - One that has its log and finds no room for its data signals
    `EXCEPTION_IN_PAGE_ERROR` in the thread that commits. The open graph
    then shows part of it. **Close the store, free some space and open
    it:** the open applies the whole transaction. A plain store takes no
    other commit until then (`store-not-accepting-error`, #10077). The
    others do, so commit nothing more there: the open would apply the
    transaction over anything committed since (#10029).
  - No commit that was reported as done was lost, and no close hid a
    failure. Data written into a hole has its room from then on.
  - With no space at all a store does not open: error 112.
- A close that could not save everything signals
  `close-lost-writes-error` and leaves the store marked as not closed
  cleanly (#10021). Recovery does not bring such writes back; a backup
  does.

## Replication

- A master and its slaves, and a hub and its devices, work as on Linux,
  and the two systems can be mixed.
- **The firewall.** The first time a program listens, Windows asks whether
  the network may reach it. A question that is dismissed leaves rules that
  block the program, `sbcl.exe` for instance: slaves and devices on other
  hosts then get no answer, and go on trying. Change the inbound rules, or
  bring them in through a tunnel. Two programs on one host reach each other
  whatever the rules say.
- One port, one master or hub. One that asks for a port that another
  program listens on, on every address or only on this host's own, gets
  `usocket:address-in-use-error`, and a program that comes later gets an
  error too. A port that was just closed is free at once. Only IPv6 is
  apart: a program that comes later and listens on `[::]` can have the same
  port number, and so can one that was there first and takes IPv6
  connections alone.
- Windows takes two seconds to say that nobody listens on a port, where
  Linux says so at once. So the attempts to connect are that much slower.
- A master that is killed or closes is noticed at once. One that vanishes,
  its host without power for instance, is noticed in about two minutes, by
  TCP keep-alive (`*replication-keepalive*`). Tried with a slave on
  Windows and its master on Linux behind a container whose network was
  taken down (2026-12-30): it noticed at the time that the settings give,
  and when the network came back it connected again and got what it had
  missed. The other way round, a slave that vanishes from a master on
  Windows, has not been tried.
- A slave or a device on a disk that is almost full: see "Files".

## REST and the GUI

- `start-rest` and `start-gui` work as on Linux. An IPv6 address works too,
  but `::` is every IPv6 address and no IPv4 one, where Linux takes both.
- A port that another program listens on, on every address or on the
  server's own, gets `usocket:address-in-use-error`, as under
  "Replication". A program that comes later and asks to share it may still
  listen on every address beside a server that is on `127.0.0.1` only; the
  server's own clients never reach that program.
- What this section says of the port and of connections holds for those two
  functions. A program that serves `make-gui-app` through a listener of its
  own has that listener's behaviour.
- **No HTTPS** from the server itself: see "TLS". REST takes its user's
  password in the address of a request, so keep it on `127.0.0.1`, or put
  a program that speaks HTTPS in front of it.
- The firewall asks its question for a server on any other address than
  `127.0.0.1`: see "Replication".
- **A request for one of the GUI's files** is refused when Windows would
  read its name otherwise than as a plain file: a drive, another host, a
  device such as `NUL`, a stream, a name that ends in a dot.
- A client that goes on sending after the server has answered and closed
  holds its connection for two seconds at most, so that the answer reaches
  it. Of such connections 32 are held at once
  (`graph-db::*linger-limit*`); a client beyond them may see a reset
  connection in place of its answer, the 503 of a full server for
  instance (#10089).
- `visualize` writes `graph.dot` in the user's temporary folder unless it
  is given a file.

## REST users

- **Each login runs `openssl`**, on every system. Windows has none of its
  own. Git for Windows brings one, though not on the `PATH`; name it, or
  another, before the first login (older ones have `mingw64` for `ucrt64`).
  Without one a login answers 500, and the log says which program could not
  be run and which variable names it.

  ```
  (setf graph-db::*openssl-bin*
        "C:/Program Files/Git/ucrt64/bin/openssl.exe")
  ```

- **To add a user without `htpasswd`**, which Git does not bring, have
  `openssl` make the entry and add it to the password file: `rpasswd` in the
  folder the server was started in, or what `graph-db::*rest-passwd-file*`
  says. In PowerShell:

  ```
  $OutputEncoding = New-Object Text.UTF8Encoding $false
  $h = Read-Host "Password" |
    & "C:\Program Files\Git\ucrt64\bin\openssl.exe" passwd -apr1 -stdin
  Add-Content rpasswd "alice:$h"
  ```

  The password shows as it is typed. Git's other `openssl`, in `usr\bin`,
  will not do here: it takes the line end that PowerShell adds for a part of
  the password. Use `Add-Content`, not `>>`, which may write UTF-16 or a mark
  at the start of the file: neither is read. To remove a user, delete the
  line.
- `add-rest-user` and `delete-rest-user` need `htpasswd` from Apache httpd
  2.4: by its name from the `PATH`, or where `graph-db::*htpasswd-bin*`
  says. Tried with Apache Lounge's build of 2.4.72 (2026-12-30).
- The file may have Windows line ends or others, on any system.

## TLS

Windows has no OpenSSL, so loading `graph-db` there sets
`:hunchentoot-no-ssl` before Hunchentoot loads. A program that wants TLS
from Hunchentoot itself installs OpenSSL and loads Hunchentoot first.

## Memory

- A heap filled by many objects kills the process, as on Linux. One
  allocation larger than what is left signals `heap-exhausted-error`.
- Windows counts every page of heap in use against RAM plus the page
  file. When that runs out SBCL dies, however far its own heap is from
  its limit. Give the machine a page file that covers the heap limit
  (`--dynamic-space-size`) of every Lisp on it.
- The engine's mapped files are not counted against it.
- A file that grows is not mapped again: each growth adds a view behind
  the last, in address space reserved when the file was opened. So
  readers take no lock, as elsewhere. `win32-map.lisp` has the calls.

## Speed

Operations a second unless the row says otherwise, from one full run of the
speed suite on each machine (2026-12-25). `windows-1` is a laptop with two
cores; `linux-xen-1` is a virtual server that was busy with other work.
**The machines differ, and so do their SBCLs (2.6.11 and 2.6.6), so the
ratio of the two columns is no measure of the port.** How they were taken: `docs/perf-baselines.md`.

| | `windows-1` | `linux-xen-1` |
|---|---|---|
| nodes inserted, many to a commit | 10,801 | 5,873 |
| nodes with an indexed slot inserted | 8,582 | 4,294 |
| nodes looked up by id | 58,069 | 263,148 |
| lookups in an ordered index | 23,220 | 17,376 |
| two-hop walks between claims | 1,066 | 608 |
| nearest ten of 20,000 vectors | 50 | 27 |
| close and open again, in seconds | 1.9 s | 3.2 s |
| reads and writes of several threads | 992 | 3,164 |
| commits of one node each | 294 | 1,514 |
| commits to eight graphs at once | 418 | 10,869 |

- **Commits.** What to plan for is the last three rows. They were taken
  before the commit log (#10077), which changed them. On `windows-1`,
  before and after it, the middle one of three rounds (2026-12-26):

  | | Before | After |
  |---|---|---|
  | one writer, one node to a commit | 323 | 330 |
  | the same with `:durability :relaxed` | | 1,424 |
  | one writer, one edit to a commit | 357 | 321 |
  | 4 writers | 671 | 834 |
  | 16 writers | 611 | 1,501 |
  | reads and writes of eight threads | 1,264 | 2,542 |
  | commits to eight graphs at once | 628 | 1,262 |

  A lone commit still takes about 3 ms, now about three quarters of it the
  flush of the disk, which it did not make before. Commits that wait at the same
  time share one. Put many changes in one commit where the program allows
  it.
- **Lookups by id** differ by the heap, which was 2 GB on the laptop and 16
  GB on the server. A garbage collection lets go of the nodes that the
  engine keeps in memory, and a small heap is collected more often. The
  server with a 2 GB heap made 59,000 to 70,000 a second in four tries.

## Running the tests

In Git Bash, from the checkout:

```
tests/windows.sh             # the suites and systems that pass there
tests/windows.sh NAME...     # these; graph-db/rules-test is a system
tests/windows.sh --rest      # the main suite's others: what fails yet
tests/run-suite.sh SUITE     # one suite, loaded from scratch
```

- What passes is listed in `tests/windows-suites.txt`: suites of
  `graph-db/test`, and whole test systems, whose names have a `/`. A
  change that makes one pass adds it.
- The whole list takes about 67 minutes on the laptop of "Speed", the
  ten systems about 20 of them.
- `COVER_SUITES="..." tests/coverage.sh` measures the named suites.
- CI has no Windows host. Run `tests/windows.sh` on one after a change
  that can matter there and before a release, and after one that touches
  commits or recovery also these, one at a time:

  ```
  tests/count-journal-kill.sh
  KJ_BACKEND=bplus-tree tests/count-journal-kill.sh
  tests/lhash-split-kill.sh
  tests/commit-kill.sh
  ```

- `tests/replication-runs.sh` runs a master and a slave, and a hub and its
  devices, as processes of their own, in about three minutes. With a Linux
  host at hand it runs either end there (`tests/README.md`). Run all three
  ways after a change to replication.
- `tests/gui/run-page-drive.sh` clicks through the GUI's page in a
  browser. With `ON_HOST` the browser is on a Linux host and the server
  here (`tests/README.md`), in about four minutes. Run it after a change
  under `gui/` or to `http-listener.lisp`. A run with node on Windows
  itself has not been tried.
- The heap is 2048 MB; `GRAPH_DB_TEST_HEAP` sets another.
- Each has a temporary folder of its own, deleted after it, and is
  stopped when less than 20 GB of the disk is free
  (`SUITE_MIN_FREE_GB`), or after 900 seconds (`SUITE_TIMEOUT`).
- One suite runs at a time; `SUITE_JOBS` sets another number, for the
  suites only: the systems never run two at once. Five images
  flushing mapped files at once ended in a blue screen in Windows' own
  `ntfs.sys` (Windows 10 22H2, 2026-12-23), and each may take the whole
  heap.
- FiveAM and Drakma come from Quicklisp. The runners load
  `tests/features.lisp` first, which has Drakma leave OpenSSL out; do the
  same before loading a test system by hand.
- The tests of symbolic links need Developer Mode, or skip; those of
  `peer-compact-suite` fail without it.
