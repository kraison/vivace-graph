# Replication on Windows: implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** approved by Kevin on 2026-12-25, to be built in one session.

**Goal:** A master and its slaves, and a hub and its devices, work on
Windows and between Windows and Linux, and a slave whose master goes away
finds it again (#10011; phase 2 of the port).

**Architecture:** The engine gets a wait of its own for a socket, used in the
three places that wait today, because usocket's cannot be trusted on Windows.
The two loops that accept connections become one function, so what Windows
needs is said once. The rest is small and local: how a lost connection is
recognised, the numbers of the keep-alive options, and a question about disk
room before a slave or a device applies what it was sent. The wire format
does not change, and nor does what Linux and macOS do.

**Tech stack:** Common Lisp (SBCL 2.6.11), usocket 0.9.0, CFFI, Winsock,
FiveAM, Bash, ssh.

**Spec:** `docs/superpowers/specs/2026-12-23-windows-port-design.md`, 4.7 and
5 (phase 2); #10011 and its three comments.

## What was measured first (2026-12-25, at 944c114)

| On Windows | As it is | With a trial of this plan |
|---|---|---|
| `slave-connection-suite` | 17 of 77 checks fail | 81 pass, 1 skipped |
| master and slave run | fails: the slave never reconnects | 18 of 18 |
| the three peer runs | pass | one of them again: 21 of 21 |
| Linux master or hub, Windows slave or devices: the four runs | | pass: 18, 12, 21 and 44 checks |
| Windows master, Linux slave, through an ssh tunnel | | 18 of 18 |

- **usocket's wait** misses what is already in the stream's buffer: of two
  transactions sent in one write, the second was never applied, five times
  of five. It never says that the far end closed, so a slave whose master
  went away waits for good.
- **What works in its place:** ask the stream (`listen`), then ask the socket
  with Winsock's `WSAPoll`. That reported data, a clean close and a killed
  process at once (an end after 0 ms, a kill as it happened), and an idle
  socket after exactly the time asked for. A call costs 3 microseconds.
- **usocket's wait also changes the socket.** One accepted after it is in
  non-blocking mode. SBCL's own writes do not mind: 40 MB in one write
  reached a reader that began a second late. `WSAPoll` leaves it alone.
- **A port:** without `:reuse-address` a second listener is refused with
  `address-in-use-error`, and a port just closed can be taken again at once,
  also while a connection of the old listener is open. With it, two shared
  one.
- **A slave that left** shows up at the second write to it, as a stream error
  whose text is "The specified network name is no longer available.", in the
  language of the system. After 50 dropped slaves no handle was left over.
- **An unreachable host** (10065) comes as a bare socket error, which usocket
  does not name on Windows. So a device's sync would give up at once there,
  and tries again on Linux. A refused connection takes 2 s to fail, an
  address that does not answer 21 s.
- **Keep-alive:** the options are 8, 3, 17 and 16, and read back as set.
  `getsockopt` fills only one octet for the first, so the tests' helper must
  clear its integer before the call.
- **Disk room:** with the question asked before the received file gets its
  name, a slave told twice that the disk was full asked its master again
  twice, applied the transaction the third time, and left no file behind.
- **A device's reader runs ahead of its writer,** and what waits between them
  has no limit. A question asked as each piece arrives would not count what
  still waits, so the writer asks, just before it applies. Tried: with the
  disk full at the second of three nodes the first stayed, the caller got
  the error, and the next pull brought all three.
- **The tests' stub master waits with usocket too,** which is why some checks
  fail that say nothing about the engine.
- **Windows Firewall** asks about SBCL the first time it listens. When the
  question is dismissed, connections from other machines are blocked. The
  runs here use loopback and need no answer.

## Choices to check

These are proposals of this plan, not decisions made before it.

1. **A device asks for disk room too.** #10011 names the slave. A device
   applies what it pulls with no log file at all, so a full disk would hurt
   it more. Its writer asks before each piece it applies. Refused once, it
   applies nothing more of that pull, `peer-sync` signals
   `disk-room-low-error`, and the next sync brings the rest.
2. **On Windows any stream error at a write to a slave counts as "the slave
   has left".** The text cannot be compared, because it is translated. It
   changes only what is logged: the session ends in both cases.
3. **A master that vanishes without closing is not simulated on Windows.** On
   Linux a test drops its packets with `nft` in a namespace. Windows has
   nothing like it without administrator's rights. There the test reads the
   options back from the socket; that the system then acts on them is
   Microsoft's documentation, and `docs/windows.md` will say so.
4. **The runs across two systems stay a script run by hand,** after a change
   to replication. CI has no Windows host.
5. **A second master on a taken port fails as on Linux today:** the listening
   thread signals. Making `make-graph` itself refuse would be a change on
   every system, and is not in this unit.

**Not in this unit:** REST and the GUI (#10012); the wider change of how
slaves and devices apply (#10046), which waits for the new log; and that
under CCL, on Linux as well, a slave that left is logged as an error, because
CCL's condition has another form (#10073).

## Global constraints

- Lisp: spaces only, 80 columns at most, terse comments that point at the
  spec or an issue.
- Public repository: no host names, addresses or user names, and no private
  project is named, in code, docs, commit messages or issues.
- No assertion of an existing test is changed. A helper may wait another
  way, and a test that was skipped on Windows may run there.
- Linux and macOS keep their behaviour. ECL and CCL load the same files:
  whatever is Windows' own is behind `#+win32`.
- FiveAM names share one package: grep `tests/` before naming a test.
- On Windows one run that maps files goes at a time, and stops when less than
  20 GB of the disk is free.
- No system, firewall or network setting is changed on any machine, and
  nothing is downloaded.
- One branch off `windows-port`: `replication-10011`. `origin/experiment` is
  merged into `windows-port` first. Nothing is pushed.
- Every commit that changes source changes a doc: the CHANGELOG under
  "Unreleased", and `docs/windows.md` where it says otherwise.

"Run: NAME" means `tests/windows.sh NAME` on Windows. "Linux check: SUITES"
means what it does in `2026-12-23-windows-first-store.md`, "The Linux check".

## Review focus

1. **A master killed half way through sending a transaction.** The connection
   is reset, not closed. The slave drops the half, connects again and gets
   all of it. Task 1.
2. **A transaction of several megabytes that arrives in pieces,** with pauses
   longer than the wait. It is applied once and whole. Task 1.
3. **A port that is taken,** by another master or by another program. The
   newcomer gets an error, and the one that has the port goes on. Task 2.
4. **A master that closes and opens again at once on its port,** while old
   connections are still there. It listens again. Task 2.
5. **A device whose disk fills part way through a pull.** What it applied is
   whole, and a sync with room again brings the rest. Task 5.

## Files

| File | What changes |
|---|---|
| `win32.lisp` | loads Winsock; `%socket-ready-p` |
| `transaction-streaming.lisp` | `wait-for-socket`, `listen-on-port`, `accept-connections`; lost connections; keep-alive on Windows; disk room for a slave |
| `peer-streaming.lisp` | the hub's loop uses `accept-connections`; disk room for a device |
| `tests/win32-tests.lisp`, `tests/slave-connection-tests.lisp` | new tests; the stub master waits as the engine does |
| `tests/applied-flag-tests.lisp`, `tests/disk-room-tests.lisp` | one test sends in one piece again; the new questions |
| `tests/replication/`, `tests/peer-replication*/` | the runners share `tests/env.sh`; each end may be elsewhere |
| `tests/on-host.sh`, `tests/replication-runs.sh` | new: one end on another host; all four runs |
| `tests/windows-suites.txt`, `docs/windows.md`, `tests/README.md`, `tests/replication/README.md`, the manual, the design, `CHANGELOG.md` | what is true now |

### Task 1: A slave sees what is there, and that its master has gone

**Files:** `win32.lisp`, `transaction-streaming.lisp`,
`tests/win32-tests.lisp`, `tests/slave-connection-tests.lisp`,
`tests/applied-flag-tests.lisp`.

**Interfaces, produced:**
- `(graph-db::%socket-ready-p handle seconds)`, Windows only: true when the
  socket has something to read, its end or an error included, or a
  connection to accept; NIL after SECONDS, a real.
- `(graph-db::wait-for-socket socket seconds)`, everywhere: the same for a
  usocket, a connection or a listener. NOTINLINE.

- [x] **Step 1: The failing tests,** in `slave-connection-suite`, all on
  every platform but the last:

  | Test | What it asserts |
  |---|---|
  | `a-wait-sees-what-the-stream-holds` | the far end writes 8 octets, 4 are read: `(wait-for-socket client 1)` is true |
  | `a-wait-sees-the-end` | the far end closes: true, and `read-packet` then signals `eof-socket-error` |
  | `a-wait-ends-in-time` | nothing sent: NIL, after at least 0.3 s of `3/10` and less than 2 |
  | `a-wait-sees-a-connection-to-accept` | on a listener: NIL, then true once a client has connected, and the accept returns |
  | `two-transactions-in-one-write-both-arrive` | the stub sends `tx1` and `tx2` as one vector: the slave reaches `id2`, asked `(0)`, and nothing ended its loop |
  | `a-slave-reconnects-after-a-reset` | the stub sends all but the last packet of `tx2`, sets `SO_LINGER` to 0 seconds and closes: the slave reaches `id2` from the next connection and asked `(0 id1)` |
  | `a-large-transaction-arrives-in-pieces` | one transaction with a 3 MB label, sent in 7 pieces with 1.2 s after the first two: the slave reaches its id, asked `(0)`, and has the whole label |
  | `w32-a-wait-leaves-the-socket-blocking` (`w32-suite`) | after `wait-for-socket` on the listener, a `recv` with `MSG_PEEK` on the accepted socket waits for the octet sent 0.5 s later and does not fail with 10035 |

- [x] **Step 2: See them fail.** First with `wait-for-socket` defined as
  usocket's wait on every platform. Run: `slave-connection-suite`,
  `w32-suite`. Expected on Windows: the tests of the stream's buffer, the
  end, both in one write, the reset and the blocking mode fail, and the
  others pass. Expected on Linux: all pass.
- [x] **Step 3: `%socket-ready-p`** over `WSAPoll`: a `WSAPOLLFD` of 16
  octets (the socket at 0, 64 bits; events at 8, `#x300`; revents at 10), the
  time in milliseconds. Any answer but 0 is true, an error of the call
  included: the read that follows says what is wrong. `ws2_32.dll` is loaded
  with the other three libraries.
- [x] **Step 4: `wait-for-socket`:** on Windows `listen` on the stream of a
  connection, then `%socket-ready-p`; elsewhere usocket's wait with
  `:ready-only t`. `wait-for-master` and both accept loops use it, and so do
  the four waits of the tests' stub master.
- [x] **Step 5: `a-slave-goes-on-past-a-stuck-file` sends both transactions
  in one session without the pause between them,** as it did before the
  port, and its comment goes.
- [x] **Step 6: Run:** `slave-connection-suite`, `applied-flag-suite`,
  `w32-suite`. Expected: 0 failures; the two keep-alive tests and the one
  that needs a namespace skip. **Linux check:** the first two.
  **Commit** (`a slave on Windows sees that its master has gone`).

### Task 2: Two masters cannot share a port

**Files:** `transaction-streaming.lisp`, `peer-streaming.lisp`,
`tests/slave-connection-tests.lisp`.

**Interfaces:**
- Consumes: `(wait-for-socket socket seconds)`.
- Produces: `(graph-db::listen-on-port port)` => a listener for octets on
  every address; signals `usocket:address-in-use-error` when the port is
  taken. `(graph-db::accept-connections graph make-handler name)`: listens
  on GRAPH's replication port until its replication is stopped, and runs
  `(funcall make-handler graph socket)`'s function in a thread called NAME
  for each connection.

- [x] **Step 1: The failing tests:**
  - `a-taken-port-is-refused`: with a listener on port P, `listen-on-port`
    signals `usocket:address-in-use-error`, and so does each of
    `server-accept-loop` and `peer-server-accept-loop`, called directly with
    a graph object whose replication port is P. The first listener still
    accepts a connection afterwards.
  - `a-port-just-closed-is-taken-again`: a connection to the first listener
    is open at both ends when that is closed; `listen-on-port` succeeds at
    once, and a client reaches the new one.
- [x] **Step 2: See the first fail on Windows:** all three calls share the
  port. The loops would run on, so the test gives them a graph whose
  replication is already set to stop.
- [x] **Step 3: The two functions.** `:reuse-address` is `t` everywhere but
  on Windows, where it is `nil`, with a comment of one line that says why.
  `server-accept-loop` and `peer-server-accept-loop` keep their names and
  become one call each. The comments about CCL's element type move with the
  code.
- [x] **Step 4: Run:** `slave-connection-suite`. **Linux check:** the same,
  and the four runs under SBCL, ECL and CCL on Linux, since the loops are
  every Lisp's. Expected: all pass. **Commit** (`two masters cannot share a
  port on Windows`).

### Task 3: A slave that left, and a master that cannot be reached

**Files:** `transaction-streaming.lisp`, `tests/slave-connection-tests.lisp`.

**Interfaces:** `broken-pipe-error-p` and the types `broken-pipe-error` and
`retryable-network-error` keep their names.

- [x] **Step 1: The failing tests:**
  - `a-write-to-a-slave-that-left-is-known-as-one`: over a socket pair whose
    client closed, packets are written until one signals, 50 at most; the
    condition satisfies `broken-pipe-error-p`. A `simple-error` and an
    `end-of-file` made by hand do not. Skipped under CCL (#10073).
  - `an-unreachable-master-is-tried-again`: conditions of type
    `sb-bsd-sockets:socket-error` with the errno of an unreachable host
    (10065) and of a host that is down (10064) are `retryable-network-error`,
    and one with 10013 is not. Windows only.
- [x] **Step 2: See both fail on Windows.** The first passes on Linux.
- [x] **Step 3: `broken-pipe-error-p`** is also true on Windows for a
  `stream-error` that is not an `end-of-file`. **`retryable-network-error`**
  gets, on Windows, a `satisfies` for those two numbers.
- [x] **Step 4: Run:** `slave-connection-suite`. **Linux check:** the same.
  **Commit** (`lost connections are recognised on Windows`).

### Task 4: Keep-alive

**Files:** `transaction-streaming.lisp`, `tests/slave-connection-tests.lisp`,
`tests/windows-suites.txt`.

- [x] **Step 1: The two tests skipped on Windows run there:**
  `a-replication-connection-probes-a-silent-far-end` and
  `a-slave-turns-keep-alive-on-when-it-connects`. `%sv-getsockopt` clears its
  integer first and passes the socket with the engine's own foreign type.
- [x] **Step 2: See them fail:** the options read 0 and the system's
  defaults (7200, 1 and 10).
- [x] **Step 3: The numbers for Windows:** `SOL_SOCKET` `#xffff`,
  `SO_KEEPALIVE` 8, `TCP_KEEPIDLE` 3, `TCP_KEEPINTVL` 17, `TCP_KEEPCNT` 16. A
  socket is 64 bits wide there and an `:int` elsewhere: one foreign type,
  `(cffi:defctype socket-fd ...)`, for `%setsockopt-int` and the tests.
- [x] **Step 4: Run:** `slave-connection-suite`. Expected: 0 failures, one
  skip. It joins `tests/windows-suites.txt`, and its line in the header
  goes. **Linux check:** the same, and `tests/slave-keepalive.sh`.
  **Commit** (`keep-alive on Windows`).

### Task 5: A slave and a device ask for disk room

**Files:** `transaction-streaming.lisp`, `peer-streaming.lisp`,
`tests/disk-room-tests.lisp`.

**Interfaces:** uses `(check-disk-room graph &optional size)`, which signals
`disk-room-low-error`, and the tests' `with-disk-room`. The room is not known
on Linux and macOS, so nothing is refused there; the tests swap
`%disk-room` and run everywhere.

- [x] **Step 1: The failing tests,** in `disk-room-suite`:
  - `a-slave-on-a-low-disk-asks-again`: the stub sends one transaction in
    each of three sessions, and the disk is full twice. The slave reaches the
    id, asked `(0 0 0)`, no error ended its loop, and no `.txn` file was
    there at any question.
  - `a-slave-asks-for-room-by-the-size`: a transaction with a 1 MB label,
    the minimum and 1 MB free: refused; with 4 MB: applied.
  - `a-device-on-a-low-disk-stops-its-pull`: three shipped nodes go through
    `peer-read-and-enqueue` and the device's own writer, and the disk is full
    at the second question. The wait for the barrier signals
    `disk-room-low-error`; the first node is there, the others are not, and
    the pull cursor has not moved. Then the three are shipped again with
    room: all are there, and the report's `:created` names all three.
  - `a-refusal-does-not-outlive-its-pull`: the disk is full at the only node
    of a pull that ends without a barrier, as when the connection is cut. A
    second pull with room applies its node and its barrier reports it.
- [x] **Step 2: See them fail:** nothing is refused.
- [x] **Step 3: The slave** asks in `stream-transaction-to-disk`, with the
  size of the file it has written, before the file gets its permanent name.
  So a refused one is no file an open would replay, and the next attempt
  writes over it. `follow-master` already turns the error into a warning and
  a new connection.
- [x] **Step 4: The device.** `peer-op` gets `size`, the octets of its writes
  on the wire, set by `peer-read-and-enqueue`. `peer-writer-loop` asks with it
  before a `:state-create`, an `:authored` or a `:purge`. Refused, it keeps the
  condition and passes over those kinds until the pull's `:barrier`, to which
  it replies with the condition, moving no cursor and forgetting none of the
  ids it has gathered. `%peer-await-barrier` signals a reply that is a
  condition. `peer-sync-session` first sends an op of the new kind
  `:pull-start`, which forgets a refusal. A `:local-write` is never passed
  over: its commit asks for itself.
- [x] **Step 5: Run:** `disk-room-suite`, `slave-connection-suite`,
  `peer-cut-pull-suite`. **Linux check:** the same, and the three peer runs
  under SBCL, ECL and CCL. **Commit** (`a slave and a device ask for disk
  room`).

### Task 6: The runs, on Windows and between two systems

**Files:** the four runners and their Lisp files, `tests/on-host.sh`,
`tests/replication-runs.sh`, `tests/README.md`,
`tests/replication/README.md`.

**Interfaces, produced:**
- The runners read `tests/env.sh`, put this checkout first in
  `CL_SOURCE_REGISTRY` (today a run in a worktree may load another tree),
  and start SBCL with `TEST_HEAP`.
- `run-replication-test.sh` gets `REPL_MASTER_LISP_CMD` and
  `REPL_SLAVE_LISP_CMD`, as the peer runs have for hub and device.
- `REPL_MASTER_HOST`, `localhost` without it: where a slave or a device
  connects.
- `tests/on-host.sh FILE`: one of those commands. Runs FILE of the checkout
  `ON_HOST_TREE` on `ON_HOST` over ssh, in the folder `ON_HOST_DIR` there,
  with the `REPL_` settings, whose paths it translates. Copies flag files,
  which have no dot in their names, both ways as they appear. Exits as the
  Lisp there did, 9 included.
- `tests/replication-runs.sh [here|master|slave]`: all four runs with both
  ends here (the default), with the master or hub on `ON_HOST`, or with the
  slave or devices there. One line a run, exit 1 if any failed. For `slave`
  it opens one ssh tunnel back to the port, so no firewall is asked. It
  makes the folder on the other host and deletes it when every run passed.

- [x] **Step 1: See today's fault:** in a worktree with a changed
  `transaction-streaming.lisp`, the runner loads another checkout.
- [x] **Step 2: The runners and the three settings.** No check in a Lisp
  file changes.
- [x] **Step 3: `on-host.sh` and `replication-runs.sh`.** Try what must fail:
  a host that does not answer, a tree that is not there, and a check broken
  on purpose at each end. Each is reported as failed, with the folder kept,
  and no ssh or Lisp process stays behind on either host.
- [x] **Step 4: The twelve runs** from Windows: `here`, `master`, `slave`.
  Expected: 18, 12, 21 and 44 checks each, no failures, under two minutes a
  run. Then `here` on Linux.
- [x] **Step 5: Docs** in the two READMEs: what each command does, and when
  to run it. **Commit** (`replication runs between two systems`).

### Task 7: The whole of it

- [x] **Step 1: Docs.** `docs/windows.md`: replication works, in the first
  paragraph and in a section of its own: the firewall's question and what
  happens when it is dismissed, a taken port, a refused connection's 2 s, how
  fast a lost master is noticed and what was not tested, a full disk on a
  slave and a device, the runs. The manual where it says "on Linux and macOS"
  for keep-alive, and in "A disk that is almost full".
  `docs/architecture.md`, which cites lines of `transaction-streaming.lisp`.
  The design's phase 2: what was found. The CHANGELOG.
- [x] **Step 2: On Windows** `tests/windows.sh`, everything in the list, about
  65 minutes, and `tests/check-build-warnings.sh`.
- [x] **Step 3: On Linux** the main suite, `tests/check-build-warnings.sh`,
  `tests/slave-keepalive.sh`, and `tests/replication-runs.sh` under SBCL, ECL
  and CCL.
- [x] **Step 4: Coverage.** `tests/coverage.sh` and
  `tests/coverage-report.py changed` on both systems. Each line no test ran
  gets a test or a reason. For each fix, take it out and watch its test fail.
- [x] **Step 5: One fresh reviewer** of the whole branch, with this plan, the
  spec and the review focus. One pass of fixes, each with a test that failed
  first.
- [x] **Step 6: Merge into `windows-port`,** close #10011, update #10003 with
  what the second phase gave. Pushing waits for Kevin's word; then the arm64
  and Linux runs are started by hand.
