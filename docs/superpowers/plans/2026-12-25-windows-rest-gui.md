# REST and the GUI on Windows: implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** approved by Kevin on 2026-12-25, to be built in one session.

**Goal:** The REST server and the GUI work on Windows and give nobody more
there than they do on Linux (#10012; phase 3 of the port, its last).

**Architecture:** Four small changes, nearly all of it behind `#+win32`.
The GUI refuses a path that Windows reads in another way before it looks
anything up, and asks the engine where a file really is. The HTTP listener
gets a Hunchentoot acceptor of the engine's own on Windows, which has its port
alone, ends idle connections and closes without losing an answer. The two
programs REST users need get settings. Then the suites and the browser run
join the Windows list.

**Tech stack:** Common Lisp (SBCL 2.6.11), Hunchentoot 1.3.1, Clack, usocket
0.9.0, FiveAM, Drakma, Bash, a Chromium browser, node 22.

**Spec:** `docs/superpowers/specs/2026-12-23-windows-port-design.md`, section
5 (phase 3) and choices 2 and 6 in section 9; #10012.

## What was measured first (2026-12-25, at 8935999)

| On Windows | As it is | With a trial of this plan |
|---|---|---|
| `rest-suite` | 5 of 125 checks fail | 128 pass |
| `rest-http-suite` | 1 of 33 checks fails | 33 pass |
| `graph-db/gui-test` | does not compile; with that line replaced 3 of 1,566 checks fail | 1,579 pass |
| the GUI in a browser, `run-page-drive.sh` | does not start | 197 of 200 checks; the other three fail as well with a Linux server that far away |

- **Why the GUI's tests do not compile:** one line calls `sb-posix:symlink`,
  which SBCL does not have on Windows.
- **A request can make the server look at another machine.** For
  `/%5C%5C127.0.0.1%5Cshare%5Cx` the GUI asked for `//127.0.0.1/share/x`
  before it refused the path. With a real host's name, Windows logs in there
  as the user who runs the server. A drive (`/C:/Windows/win.ini`), a pipe and
  a file's hidden stream were asked for too, and `/index.html::$DATA` was
  served.
- **A link leads out of the static folder.** SBCL's `probe-file` follows no
  link on Windows, so the check after it sees the link's own place. A
  junction and a symbolic link to a file outside were both served. The check
  does not look at the drive either.
- **A second server on a taken port starts,** and takes some of the first
  one's connections. It cannot be stopped: the connection that should wake it
  reaches the first. Another program can share the port as well.
- **Hunchentoot's limit for idle connections does nothing.** It ends one after
  20 s on Linux. On Windows two were still there after 51 s, each with its
  thread, and Hunchentoot has 100. SBCL's stream takes the limit and does not
  keep to it, and the socket's own option (`SO_RCVTIMEO`) has no effect.
- **What works in its place:** a thin stream between Hunchentoot and the
  socket that waits with the engine's `wait-for-socket` before it reads.
  Tried: a silent connection, half a request and an idle keep-alive all end at
  the limit. A request sent 2 s late, one in two halves and a body in pieces
  are answered. A small request takes as long as without it, a body of 5 MB
  0.44 s instead of 0.27 s.
- **A refusal can get lost.** The GUI answers a body over 64 KB with 413 and
  does not read it. Windows then throws away what the client has not read
  yet: a client that sends everything before it reads got the 413 in 2 of 75
  tries, on Linux in every try up to 200 KB. curl, which reads while it
  sends, always got it. When the server says "no more from me", then reads
  and drops what still comes for up to 2 s, it was 75 of 75. Two hundred small
  requests took 1.3 ms each with all of this in place.
- **A body sent in chunks** holds its thread until the idle limit and then
  gets a 500, on Linux. On Windows it holds it for good; with the stream
  above it ends as on Linux.
- **A password file with Windows line ends refuses the right password.** The
  carriage return counts as part of the hash. Apache's `htpasswd` for Windows
  writes such files, and `openssl` there ends its own line so.
- **The two programs:** `openssl` comes with Git for Windows; `htpasswd` does
  not. SBCL finds a program by `PATH` and not in the current folder, and hands
  over arguments with quotes, spaces and a trailing backslash whole. An
  accented password gives the same hash as on Linux. A missing program is an
  error already, which does not name the setting.
- **The browser runner does not start** because SBCL's input comes through a
  FIFO, which a Windows program reads as already ended. Bash's
  `exec 3> >(exec sbcl ...)` holds it open there, and gives the process id
  and the exit code. The run makes 199 checks on Linux.
- **Where the browser stands matters.** The nearest host with node is 190 ms
  away. With the browser on Windows and node there, double clicks came too
  slowly, and 95 checks took nine minutes. With node and the browser both
  there and only the page's requests going to Windows, 197 of 200 passed in
  three and a half. A Linux server behind a proxy that adds 190 ms failed the
  same three: they look before a far server has answered.
- **The same on both systems, and left alone:** a client that never reads its
  answer holds its thread until it closes.

## Choices to check

1. **What the GUI refuses on Windows:** a part of a path with
   `\ : * ? " < > |` or a control character, one that ends in a dot or a
   space, and the names of devices (`con`, `nul`, `com1`...), with any ending.
   No file of the GUI has such a name, and a host that serves its own folder
   could not have made most of them.
2. **The idle limit and the lingering close are part of this unit.** The
   design does not have them, because they were not known. Without the first,
   100 silent connections stop a REST server on Windows for good. Without the
   second one GUI test fails there, and changing the test would hide that a
   client is not told why it was refused.
3. **A carriage return at the end of a line in the password file is dropped on
   every platform,** the one change of behaviour that Linux and macOS see. No
   hash can end in one, and a file may have been written on Windows.
4. **`htpasswd` stays an outside program,** as decided on 2026-12-23. Since
   Windows has no common way to get it, `docs/windows.md` says how to make a
   user's line with `openssl` alone. `*htpasswd-bin*` may also be a list, a
   program and its first arguments (`("wsl" "htpasswd")`), which the tests
   need as well.
5. **The browser run needs another host for now.** The laptop has a browser
   but no node, so node and a browser run on the Linux host and only the
   server on Windows. Nothing is downloaded. With node installed on Windows
   the same command would run all of it there. That the page also works in a
   browser on Windows is checked once by hand.
6. **HTTPS stays out,** as OpenSSL does (choice 2 of the design). The page
   says so, because a REST login sends its password in the request.

## Global constraints

- Lisp: spaces only, 80 columns, short comments that point elsewhere.
- This is a public repository. No host names, addresses, user names or
  private projects in code, docs, commits or issues.
- No assertion of an existing test changes. A test that cannot apply on
  Windows is skipped by name with its reason.
- What Linux and macOS do does not change, but for choice 3 and the text of
  the error for a missing program (task 3). Windows code stands behind
  `#+win32`.
- SBCL only on Windows. The code still builds on CCL and ECL elsewhere.
- On Windows one test run at a time that maps files, and none below 20 GB of
  free disk. No settings of the system, the firewall or the network change,
  and nothing is downloaded.
- A test of a path to another machine uses 127.0.0.1 only.
- Every commit of source changes a doc or the CHANGELOG, or says
  `[skip-docs]` and why.
- A new test is seen to fail first. For each fix, every twin is tested: REST
  and the GUI, one address and all, a file and a folder, a link and a
  junction.

## Review focus

Most likely first. Each has its test in the task named.

1. A path in a form nobody listed (`/a/%5C%5Chost/x`, `/css%2F..%5Cx`, a
   device name with an ending, a letter in the other case): refused before any
   lookup, over HTTP too (task 1).
2. A slow but honest client: a large body with pauses shorter than the limit
   is taken whole, and a request that takes longer than the limit to *answer*
   is not cut (task 2).
3. A server stopped while connections are idle or being answered: the stop
   returns, and the port can be had again at once (task 2).
4. A static folder that is itself reached through a link, on another drive
   letter, or named in the other case: its files are served (task 1).
5. A missing `openssl` during a login: an error in the log that names the
   setting and a 500, never a "wrong password" and never a success (task 3).

## Files

| File | Task | What changes |
|---|---|---|
| `gui/server.lisp` | 1 | names refused before a lookup; where a file really is |
| `tests/scratch.lisp`, `tests/posix-tests.lisp`, `tests/scratch-cleanup-tests.lisp` | 1 | one `make-symlink` for every test system |
| `tests/gui/gui-tests.lisp`, `tests/gui/package.lisp` | 1, 2 | compiles; new tests |
| `http-listener.lisp` | 2 | the acceptor and its stream on Windows |
| `transaction-streaming.lisp` | 2 | `%listen-exclusively` takes an address |
| `tests/rest-http-tests.lisp` | 2 | new tests |
| `rest.lisp` | 3 | the settings, the line's end, the error |
| `tests/rest-tests.lisp` | 3 | the stand-in program runs on Windows; new tests |
| `algorithms/io.lisp`, `tests/algorithms/io-tests.lisp` | 4 | `visualize`'s default file |
| `tests/gui/run-page-drive.sh` | 5 | runs in Git Bash; browser on another host |
| `tests/gui/page/checks-*.mjs` | 5 | three waits |
| `tests/windows-suites.txt` | 2, 3 | two suites and a system join |

### Task 1: The GUI serves its own files and asks for no others

**Files:** `gui/server.lisp`, `tests/scratch.lisp`, `tests/posix-tests.lisp`,
`tests/scratch-cleanup-tests.lisp`, `tests/gui/gui-tests.lisp`,
`tests/gui/package.lisp`.

**Interfaces, produced:**
- `graph-db-test-scratch:make-symlink (target link)`: moved there from
  `tests/scratch-cleanup-tests.lisp` with what it uses. Returns NIL where a
  link cannot be made. A folder becomes a junction on Windows.
- `#+win32 (%windows-reads-otherwise-p name)`: true when NAME, one part of a
  request path, is no plain file name to Windows (choice 1).
- `(%static-truename pathname)`: what `probe-file` answered in
  `%safe-static-path` until now, by a name that tests can swap (`notinline`).
- `(%pathname-under-p path root)`: on Windows compares what
  `graph-db::%posix-realpath` says of both.

- [ ] **Step 1: The tests compile.** Move `make-symlink`, use it in
  `static-symlink-escape-rejected`. That test now fails on Windows: status
  200, wanted 404.
- [ ] **Step 2: Failing tests:**
  - `static-paths-windows-reads-otherwise-are-never-looked-up`: with
    `%static-truename` swapped for one that records, every path of a table
    answers NIL and nothing was recorded. The table: a machine
    (`\\127.0.0.1\nosuch\x`), a drive with each slash, `c:index.html`,
    `\Windows\win.ini`, `..\server.lisp`, `css\gui.css`,
    `index.html::$DATA`, `\\.\pipe\x`, `\\?\C:\x`, `con`, `CON.js`,
    `css/nul`, `com1.txt`, `LPT9`, `conin$`, `con .js`, `gui.css.`,
    `gui.css ` and one with a control character.
  - `static-odd-paths-over-http`: `/css%5Cgui.css`, `/C%3A/Windows/win.ini`
    and `/%5C%5C127.0.0.1%5Cnosuch%5Cx` answer 404.
  - `static-a-junction-leads-nowhere`: a file behind a folder link that points
    outside answers 404, on every platform.
  - `static-a-root-behind-a-link-is-served`: `make-gui-app` with
    `:static-root` a link to a folder, and with its name in capitals (Windows
    only), serves the folder's file, one with a space and an accent in its
    name included.
  Run: `tests/windows.sh graph-db/gui-test`. Expected: those fail for the
  reasons measured above, but for the last, which passes.
- [ ] **Step 3: The two functions and the check.** The refusal comes before
  `merge-pathnames`.
- [ ] **Step 4: Run it on Windows and Linux.** Expected on Linux: no
  failures. On Windows two are left for task 2: the taken port and the
  over-large body.
- [ ] **Step 5: CHANGELOG** ("Security") **and commit** (`the GUI on Windows
  asks for no file but its own`).

### Task 2: The listener has its port alone and ends its connections

**Files:** `http-listener.lisp`, `transaction-streaming.lisp`,
`tests/rest-http-tests.lisp`, `tests/gui/gui-tests.lisp`,
`tests/windows-suites.txt`.

**Interfaces:**
- Consumes: `wait-for-socket (socket seconds)`, `%listen-exclusively (port)`.
- Produces: `#+win32 (%listen-exclusively port &key address backlog)`.
  ADDRESS as `usocket:socket-listen` takes it: a name, a dotted string, an
  IPv4 or IPv6 vector, NIL for every IPv4 address.
- `#+win32 (defclass %timed-stream ...)`: octets both ways over Hunchentoot's
  stream. Before a read that would block it waits up to the acceptor's read
  timeout, then signals `sb-sys:io-timeout`, as SBCL's own stream does
  elsewhere, which Hunchentoot handles. When closed it lingers: it ends its
  own side, then reads and drops until the client closes, for
  `*linger-seconds*` (2) at most. On every close, not only when something
  waits: that check lost 1 of 8.
- `#+win32 (defclass %windows-acceptor (clack-acceptor))`, with methods on
  `hunchentoot:start-listening` and
  `hunchentoot:initialize-connection-stream`. `start-http-listener` makes one
  on Windows; what it returns and signals does not change.

- [ ] **Step 1: Failing tests,** in `rest-http-suite`, on every platform:
  - `a-taken-port-is-refused-to-a-server`: the port held by a plain listener,
    by one with `:reuse-address`, and by another server of ours, on
    `127.0.0.1`, on every address (`0.0.0.0`) and on `::1`. Each signals
    `usocket:address-in-use-error`, and the first server still answers.
  - `a-servers-port-is-not-shared` (Windows): a listener with
    `:reuse-address` on the port of a running server is refused.
  - `a-stopped-servers-port-is-free`: stopped with an idle connection open and
    with a keep-alive open, the stop returns within 5 s and the same port
    starts again at once.
  - `an-idle-connection-is-ended`: with the acceptor's read timeout set to 1
    s, a silent connection, half a request, half a body and an idle keep-alive
    are closed within 5 s, and no worker thread is left; a chunked body gets
    the same 500 as on Linux.
  - `a-slow-request-is-answered`: with the same limit, a request sent 0.5 s
    after the connection, one in three pieces, and a body of 200,000 octets in
    ten pieces, 0.3 s apart, are answered; so is one whose handler takes 2 s.
  - `a-refusal-arrives`: a handler that answers 413 without reading, and
    bodies of 65,537, 200,000 and 2,000,000 octets sent whole before the
    client reads: on Windows it gets the 413 each time, ten times each. On
    Linux and macOS the test is skipped with the reason, a reset in mid-send
    being accepted there (#309, #446).
  - `a-client-that-never-stops`: one that goes on sending after the refusal
    is cut off within 5 s, and its thread ends (Windows).
  - in the GUI's suite `start-gui-twice-on-one-port`: the second app's start
    is refused and the first still answers.
  Expected on Linux: all pass. On Windows the tests of the port, the idle
  connection and the refusal fail.
- [ ] **Step 2: `%listen-exclusively` with an address.** `listen-on-port` calls
  it as before. `slave-connection-suite` still passes.
- [ ] **Step 3: The stream and the acceptor.** Reading takes what has arrived
  in one go, not octet by octet through the generic function, if that is
  measurably faster for a 5 MB body.
- [ ] **Step 4: Run** `rest-http-suite`, `slave-connection-suite` and
  `graph-db/gui-test` on both systems. Expected: no failures, the GUI's
  `oversize-request-body-is-refused-before-it-is-decoded` among them. The
  system then joins `tests/windows-suites.txt`.
- [ ] **Step 5: Docs** (CHANGELOG, `docs/architecture.md` where it describes
  the listener) **and commit** (`an HTTP server on Windows has its port alone
  and ends its connections properly`).

### Task 3: REST users

**Files:** `rest.lisp`, `tests/rest-tests.lisp`,
`tests/rest-http-tests.lisp`, `tests/windows-suites.txt`.

**Interfaces, produced:**
- `*htpasswd-bin*`: a program, or a list of one and its first arguments.
  `"/usr/bin/htpasswd"` as now; `"htpasswd"`, by `PATH`, on Windows.
- `*openssl-bin*`: the same for `openssl`; `"openssl"`. Internal, as
  `*htpasswd-bin*` and `add-rest-user` are.
- A program that cannot be started is an error that names the program and its
  setting, from `add-rest-user`, `delete-rest-user` and `auth-rest-user`.

- [ ] **Step 1: The tests run on Windows.** `%fake-htpasswd` returns
  `("sh" SCRIPT)` there. Expected: the two tests with the stand-in still fail,
  because the setting may not be a list yet, and three fail on the carriage
  return that `openssl` prints.
- [ ] **Step 2: Failing tests:**
  - `rest-auth-reads-windows-line-ends`: a file with CR LF, and one with both
    kinds, lets the right passwords in and refuses a wrong one.
  - `rest-auth-an-accented-password`: the known line
    `$apr1$saltsalt$cll32w9GJ4QLrImIWCQ2r.` for `p`, U+00E4, U+0436, made on
    Linux, lets it in.
  - `a-missing-program-is-named`: with each setting a name that does not
    exist, the three functions signal an error whose text has the program and
    the setting's name.
  - `rest-login-without-openssl` in `rest-http-suite`: a login answers 500,
    not 401 and not 200. (That suite stubs `auth-rest-user`; this test uses
    the real one.)
  - `htpasswd-may-be-a-list`: the stand-in gets the first arguments, then the
    same as before.
- [ ] **Step 3: The settings, the error, the line's end.**
- [ ] **Step 4: Run** `rest-suite` and `rest-http-suite` on both systems, and
  once by hand on Windows with the real `openssl`: a user whose line was made
  as the docs say logs in with curl, and a wrong password gets 401. Both
  suites join `tests/windows-suites.txt`, and its "not here yet" part goes.
- [ ] **Step 5: Docs:** `docs/windows.md`, "REST users"; the manual where it
  describes `*htpasswd-bin*`; CHANGELOG. **Commit** (`REST users on Windows`).

### Task 4: `visualize`

**Files:** `algorithms/io.lisp`, `tests/algorithms/io-tests.lisp`.

- [ ] **Step 1: Failing test** `visualize-without-a-file` (Windows only):
  called without `:file` it writes `graph.dot` in the user's temporary folder
  and returns that native path; the test puts back what was there. Expected:
  an error today, since `/var/tmp` does not exist.
- [ ] **Step 2: The default on Windows** is `graph.dot` in
  `(uiop:temporary-directory)`, a native namestring as elsewhere.
- [ ] **Step 3: Run** `graph-db/algorithms-test` on both systems. Manual and
  CHANGELOG. **Commit** (`visualize on Windows writes to the temporary
  folder`).

### Task 5: The GUI in a browser

**Files:** `tests/gui/run-page-drive.sh`, `tests/gui/page/*.mjs`,
`tests/README.md`.

**Interfaces, produced:**
- The runner reads `tests/env.sh`, starts SBCL with `TEST_HEAP`, and holds
  its input open with `exec 3> >(exec sbcl ...)` in place of the FIFO, on
  every platform.
- `ON_HOST` and `ON_HOST_TREE`, as in `tests/on-host.sh`: node and the
  browser run there, and reach the two ports of the server here through one
  ssh connection. The pictures come back to the folder asked for. Without
  them everything runs here, as now.
- `DRIVE_AT="PORT PORT"`: a server that is already running. The runner starts
  none and stops none. The far end of `ON_HOST` uses it.
- `CHROME` as now; without it, on Windows, the installed Chrome or Edge.

- [ ] **Step 1: The runner in Git Bash.** Then run it from Windows with
  `ON_HOST`. Expected: the three failures measured above.
- [ ] **Step 2: The three checks wait for what they look at,** as the others
  do, instead of for a moment: `I7 3.4 removing something else...`,
  `click #find-rows li.find-row` and `R7 3.4 another graph...`. What they
  check does not change. Expected: 199 checks from Windows, no failures, and
  no error of the page.
- [ ] **Step 3: What must fail:** a host that does not answer, a tree that is
  not there, a check broken on purpose, and the runner stopped halfway. Each
  exits with 1 or 2 and a reason, and no Lisp, browser, node or ssh process
  stays behind on either host.
- [ ] **Step 4: Run it on Linux** as before. Expected: 199, no failures.
- [ ] **Step 5: By hand,** once: `start-gui` on a store on the laptop, opened
  in a browser there: the roster, a node, a query in the workbench. This is
  what the design calls finished.
- [ ] **Step 6: Docs and commit** (`the GUI's browser run works from
  Windows`).

### Task 6: The whole of it

- [ ] **Step 1: Docs.** `docs/windows.md`: REST and the GUI work; no HTTPS and
  what follows from it; the firewall's question for a server that is not on
  loopback; REST users without `htpasswd`; the browser run. The first
  paragraph no longer names a part that is not ported. The README's list of
  platforms. The design's phase 3: what was found. `docs/architecture.md` and
  its figures if the listener's threads are drawn there.
- [ ] **Step 2: On Windows** `tests/windows.sh`, everything in the list, about
  70 minutes, and `tests/check-build-warnings.sh`.
- [ ] **Step 3: On Linux** the main suite, `graph-db/gui-test`,
  `graph-db/algorithms-test`, `tests/check-build-warnings.sh` and the browser
  run; `rest-suite` and `rest-http-suite` under CCL and ECL too.
- [ ] **Step 4: Coverage.** `tests/coverage.sh` and
  `tests/coverage-report.py changed` on both systems. Each line no test ran
  gets a test or a reason. For each fix, take it out and watch its test fail.
- [ ] **Step 5: One fresh reviewer** of the whole branch, with this plan, the
  spec and the review focus, before the long list of step 2. One pass of
  fixes, each with a test that failed first.
- [ ] **Step 6: Merge into `windows-port`,** close #10012, update #10003.
  Pushing waits for Kevin's word; then the arm64 and Linux runs are started
  by hand.

**After this unit** all three phases are finished. The design's last step, the
merge of `windows-port` into `experiment`, is a question of its own for Kevin
once CI is green.
