# Running the `graph-db` test suite

Two things about this environment cost real time during the multi-slot
index work (`#107`) and are recorded here so they don't cost it again.

## The heap a full run needs

```
sbcl --dynamic-space-size 12288 --non-interactive \
  --eval '(asdf:test-system :graph-db)'
```

CI and the runner scripts pass 12288 or 16384. That is headroom, not a
need: measured on 2026-12-03 (SBCL 2.6.6, Linux x86-64, d296c58), the
main suite passes with `--dynamic-space-size 1024` and with 4096
(17,663 checks), and the most in use after a collection was 0.12 GiB.
The need was real before 4.0.0, when `make-graph` built 131,072
index-lists per graph eagerly; the type index now starts at 4,096
slots in a mapped file and fills lazily (#530). The other suites, the
stress suites among them, have not been measured at a small heap.

A full run also exceeds most shells' default command timeout (well past
two minutes). Run it as a single backgroundable/long-timeout invocation
that writes to a file, then read the file back — don't let a wrapper
auto-background and silently lose the result.

## `graph-db/test` does not `:use #:graph-db`

The test package (`tests/package.lisp`) curates an explicit
`:import-from` list rather than `:use`-ing the whole `graph-db` package.
A newly exported symbol used unqualified in a test therefore does **not**
fail at compile time if you forget to add it to that list — it silently
interns a *fresh* symbol in `graph-db/test`, and the failure only
surfaces later as an undefined-function or undefined-variable error at
fasl-load time (or a mysteriously-never-matching `eq`/`find-class`).
This bit two separate implementers during this work. When a test needs a
symbol newly exported from `graph-db`, add it to the `:import-from` list
in `tests/package.lisp` explicitly — don't assume `:use`-style visibility.

## Individual suites

```lisp
(asdf:load-system :graph-db/test)
(fiveam:run! 'graph-db/test::index-suite)
(fiveam:run! 'graph-db/test::unique-constraint-suite)
(fiveam:run! 'graph-db/test::peer-index-suite)
(fiveam:run! 'graph-db/test::peer-unique-suite)
```

`tests/windows.sh` runs the suites that pass on Windows, each in its own
image, from Git Bash (`docs/windows.md`, #10003). Loading the tests takes
longer than most suites, so it loads them once, saves the image, and
starts each suite from it: `RUN_SUITE_CORE` names such an image to
`tests/run-suite.sh`. It works on Linux too, for several suites at once.
A name with a `/` is a test system there, run by
`tests/run-system-tests.sh`.

## The replication runs are outside the FiveAM matrix

`tests/replication-runs.sh` runs four shell scripts that are no FiveAM
suites, so `asdf:test-system` never runs them: a master and its slave
(`tests/replication/run-replication-test.sh`), and a hub with a device
that pulls, one that pushes, and two devices
(`tests/peer-replication*/`). Each end is a process of its own:
replication cannot be tested in one Lisp image, where the ends would
share process-global state such as `*buffer-pool*` and `*graphs*`. The
four load the checkout they lie in, take about three minutes together,
and run on Windows too, in Git Bash. Run them after a change to
`transaction-streaming.lisp`, `peer-streaming.lisp` or what replication
sends. Each pair is also left behind its feed's log (#10080): the
master is opened to keep none of its log and goes past its stopped
slave, which must signal `slave-behind-error` and keep its store as it
was; the hub's log goes on past its device's cursor, with an edit
whose op is gone by the next sync, which must bring it all the same.

```sh
tests/replication-runs.sh           # both ends on this host
export ON_HOST=me@linux ON_HOST_TREE=/path/to/the/same/commit
tests/replication-runs.sh master    # the master or hub on ON_HOST
tests/replication-runs.sh slave     # the slave or the devices there
```

The last two run one end on another host (#10011). They need an ssh key
that works without a password, and a checkout of the same commit there,
with SBCL and Quicklisp. `tests/on-host.sh` runs such an end and copies
the flag files the ends wait for. With `master` the ends here connect to
that host's ports 23000 to 24999; with `slave` an ssh tunnel leads back.
Run both after a change to what replication sends, or to a system's own
socket code, from a Windows host with a Linux one.

## The kill check is outside the FiveAM matrix too

`tests/count-journal-kill.sh [ROUNDS]` kills, with `SIGKILL` at a
random moment, a process that is committing creates, updates and
deletes to a store with count, unique and ordered indexes, then opens
the store and compares what those indexes answer with a scan of its
nodes (#521, #527), and looks for every claim the writer noted as
committed (#543). The FiveAM suites stop a commit at chosen points
inside one image; this is the same question asked of a real kill. It
loads this checkout (or `KJ_TREE`), takes about 25 seconds a round,
and exits 0 only when every round's indexes agree with the scan. Run
it after a change to the commit path, the replay, the skip list or
`count-journal.lisp`. `KJ_BACKEND=bplus-tree` runs it on the B+ tree
backend (#528): there the `marked` figure counts the trees an open
found a killed writer had left marked, and rebuilt. Like the script
below it runs on Windows too, in Git Bash, and starts every process from
an image of the libraries alone: one that held the engine would make the
same node ids at every start (#10028).

`tests/lhash-split-kill.sh [FIRST [LAST]]` kills a process inside a
linear hash's split, at one chosen store after another, and looks in
a new process for every entry it had put (#543). Where the script
above kills at a random moment and seldom lands in a split, this one
stops the writer inside the split first, so every round is a kill
there. A round takes a few seconds; the default is the first 40
stores. `LK_TREE` names another checkout to load: on a release
before 5.2.1 every round loses entries. Run it after a change to
`linear-hash.lisp`.

`tests/commit-kill.sh` kills a process before each step of a commit to
a plain store, 31 of them (32 for a `:strict` commit, which flushes its
log under the lock), and looks in a new process at the nodes, the edges,
every index and the commit log (#10029, #10077). `CK_ROLE` makes the
store a `master`, a `hub`, a `device` or a `slave` instead (#10078): a
peer has one step more, the record of its op, and the check asks that
every op of its log is known as applied; a slave's commit is a record
from its master, which the writer plays, with ten steps (eleven when
`:strict`). `memory`, `memory-hub` and `memory-device` are a memory
graph's three (#10079): the check opens the image and the log, and a
commit has 27 steps (29 for a hub or a device: the record of its op,
and its table of applied ops, which is on disk). With `CK_CHECKPOINT=1` a memory role's rounds are the steps of a
checkpoint that comes after an image and a commit, seven for a plain
graph, which retires segments, four for a hub and five for a device: every round's store must read as after the commit. With `CK_RETIRE=1` a
store's segments hold a record each and it keeps none of its log for a
reader that is away, so the log's own thread lets go of the fill's
record while the commit is killed (#10080); with `CK_CHECKPOINT=1` too,
a memory hub's and a memory device's checkpoint has the three steps
more that retire, seven and eight rounds. The check reads the log from
a copy of `tx/` taken before the store's open, which lets go of what it
holds: the log has every record above where it starts, which the
`CHECK` line prints. Killed before its
record is appended, the transaction must not be there at all, nor its
record; after any later step, all of it must be, and the log's last id
is the highest applied. One round runs a commit to its end, to compare
with. `CK_LEVEL` is the store's level (`strict`, `flushed`, `relaxed`);
`CK_JOBS` sets how many rounds run at once. Before the log it took 80
seconds with six on Linux, and three minutes one at a time on Windows.
Run it for each level, for each role after a change to the feed, and
with `CK_RETIRE=1` for `plain`, `master`, `hub`, `device`, `memory-hub`
and `memory-device` after a change to what a log lets go of,
after a change to the commit's steps, which `docs/commit-steps.md`
lists. `commit-steps-suite` asks the same of an
error, a time limit, the end of the thread and a warning. It is not
loaded on ECL, where a time limit can still cut a commit (#10047).

`tests/saved-image-ids.sh` saves an SBCL image with the engine in it,
starts it three times on one store, and checks that every start's nodes
are there and that no two starts made the same id (#10028). It takes
under a minute, and CI runs it. Run it after a change to how an id is
made.

`tests/slave-keepalive.sh` runs the slave connection suite in a user
network namespace (`unshare -rn`), where
`a-slave-notices-a-master-that-vanished` drops every packet between a
slave and its master with `nft`, as a master whose host lost power
would, and checks that keep-alive ends the dead connection and the
slave connects again (#552). Outside a namespace that test skips. It
needs unprivileged user namespaces and `nft`, and takes under two
minutes. Run it after a change to the slave's connection.

## The adoption check runs in two images

`tests/spacetime/adopt-links.sh` writes a store with a claim family
declared without `:links`, then opens it in a second image that
declares the same family with `:links t`, and checks that the stored
claims are read by subject, object, producer and vocabulary, that a
link claim is written beside them, and that the representation rules
hold (GH #630, design 5.8). Two images because a class is image-wide:
one image cannot hold both forms of one family. CI runs it after the
examples. It takes about a minute.

## Stores from the other system

`store-exchange-suite` opens stores that were made on Linux and on
Windows (GH #10010): `tests/fixtures/store-from-linux.tar.gz` and
`store-from-windows.tar.gz`. Each holds one that was closed, one that was
left open, one whose process ended half way through a commit, and a
snapshot. The tests read each in every way `%cs-state` knows, commit to
it, and compare it with a store that never moved. The two archives whose
names end in `-v3` are the same from storage version 3, before the commit
log, which the engine still opens (GH #10091).

The fixtures are made by `tests/store-exchange.sh FILE DIR`, each on its
own system; the script's header has the two commands. **Make the first two
again after a change to the storage format,** in the same commit, and keep
the old ones for as long as the engine opens their version. After a change
to `%cs-fill`, `%cs-commit` or `%sx-turn` all have to be made again, the
old ones with an engine that writes their version (dd1e827 for `-v3`). The
archives are public and a store holds the path it was made in: the script
refuses one with the user's or the machine's name in it, and what else it
holds is worth a look. One thing it does hold is which boot of its system
wrote it, in `count-journal.dat`: Linux's random `boot_id`, or a hash of
the machine's id and boot number on Windows. Neither has a name in it or
leads back to a machine (#10071).

## Coverage

`tests/coverage.sh [SYSTEM...]` runs each test system, the main suite
by default, in a fresh SBCL under `sb-cover`, and writes a report to
`$COVER_DIR/<system>/` (default `${TMPDIR:-/tmp}/graph-db-coverage/`),
its index `cover-index.html`. Only graph-db's own systems are
instrumented: their dependencies load first, uninstrumented. Ours are
compiled afresh in every run, since a defining form is marked while
its file compiles and a cached FASL's load marks none of it (GH #606).
The instrumented FASLs live in a cache of their own (`$COVER_CACHE`,
default `~/.cache/graph-db-coverage`), so the checkout's ordinary
build never loads them. As with that build, run one coverage run of a
checkout at a time. The main suite takes about 47 minutes under
instrumentation on the CI host, against about 36 without it (measured
once, under load, 2026-12-10; GH #601).

`COVER_SUITES`, a space-separated list, runs only those suites (or lone
tests) of the main suite: `COVER_SUITES="segment-suite posix-suite"
tests/coverage.sh`. A name the main suite does not carry is refused.

`tests/coverage-report.py` reads a report, or a directory of them
such as `$COVER_DIR` after a run of several systems, from the checkout
they measured:

- `summary DIR` prints each engine file's expressions and branches run,
  the worst branch coverage first (`--all` adds the test files).
- `changed DIR BASE` lists, on the lines this checkout changed since it
  left BASE, committed or not, the forms no test ran and the branches
  taken one way or none, and exits 1 when it lists any. A directory of
  reports is read together: a form any suite ran counts as run.
  `--forms` widens each change to its whole top-level form. Read it
  before a handoff: each line gets a test, or a reason (CLAUDE.md).

Some "not run" marks are not read, because sb-cover sets them whether
or not a test used the form (GH #606):

- in a top-level form other than a function definition (`defun`,
  `defmethod`, `def-global-prolog-functor`,
  `def-prolog-compiler-macro`, `def-gui-handler`), any outside the
  body of a closure in it: the form ran when its file loaded (a
  `defclass`, `defstruct`, `define-condition`, `deftype`, a variable's
  definition, `cffi:defcfun`, `def-vertex`). A closure's body, a
  `lambda`'s, a `:method`'s or a top-level `flet`'s local function's,
  is read: it runs when called;
- in a `defmacro`, any: a macro used only in its own file is expanded
  by a definition made while that file compiles, with no marks;
- in a lambda list, any but on a default that calls a function: a
  binding spec or a constant default, `(key :error)`, reads not run
  though a call that omits the key used it.

So a macro, a slot's initform or a constant default is tested through
the code that uses it. A branch mark's text is the part of its form
no inner mark covers, so it may be a comment or a piece of a string:
read the form around it.

Two things it lists that are not gaps:

- **A log4cl call's arguments** read as not run whenever the tests'
  log level is above the call's, because log4cl does not evaluate them.
- **A cleanup that only frees storage,** such as an index's pages
  after a build is cut short, often has no behaviour a test can see.
  Say so in the handoff.

Coverage shows code that never ran. A missing path has no code to
show, so list the ways into a behaviour and test each twin of a fix
too. The open-time twins of #599 and #600 are in
`tests/late-declaration-tests.lisp`, for each kind of index.

## Running on ECL and CCL

Neither is release-gating (CLAUDE.md); both are run in dedicated
sessions. Recorded 2026-10-07 from those runs (GH #403):

- **ECL built against the system libraries** (the usual Linux build)
  needs the development headers of what it links, or every C compile
  fails before the first FASL: `libgc-dev`, `libatomic-ops-dev` and,
  for cffi, `libffi-dev` (Debian/Ubuntu names). The first symptom is
  `fatal error: gc/gc.h: No such file or directory` while compiling
  Quicklisp's own `package` file. (Found 2026-10-30.)
- **ECL.** Warm the FASL cache once from a real TTY (`ssh -tt`, or
  `script`) before any redirected or `nohup` run: a cold build under
  redirect fails in `run-program` with ":OUTPUT argument ... does not
  have a file handle". Run under a pty. ECL buffers output, so a frozen
  log does not show the current test; attach `gdb` to find it. Raise the
  GC heap cap first: `(ext:set-limit 'ext:heap-size 0)`.
  A silent exit with status 0, or every thread in `futex_wait`, after a
  deep recursion is a frame stack overflow that some handler left by a
  non-local exit: ECL does not survive that (#495; `select` guards its
  own queries).
  `SEGMENTATION-VIOLATION` on a thread that was only looking a package
  up means another thread was in `delete-package`: ECL's `find-package`
  takes no lock (#498). A test that deletes a package can still meet
  it. To get the native frame, run ECL as gdb's child and print a
  backtrace at each `SIGSEGV`; ECL also raises that signal on purpose
  to deliver interrupts, so read the first one.
  On macOS, raise the descriptor limit first (`ulimit -n 4096`): the
  main suite holds about 260 descriptors at its peak (measured on
  Linux x86-64, 2026-12-03; they are released again), and a macOS
  shell allows 256, so a test that opens a pipe at the peak fails with
  "Too many open files" (#533).
  The clock is a whole second: `%st-now` breaks ties by a nanosecond,
  so the first stamp of a second is that second exactly, and a test
  that stamps "the cursor plus a second" can tie with a later row
  (#533, #535).
- **CCL (Linux only).** Run with `< /dev/null` and a hard `timeout`: on
  error CCL drops to a stdin listener, and an EOF'd listener exits 0, so
  a crash would read as success. Keep driver scripts out of `/tmp`
  (unverified: this looks like the `TEMPORARY-FILES:` logical pathname).
  The main lane runs whole since #118's fix; before it, the two
  growing-writes tests had to be removed from the suite by hand. Before
  #434 the detach and system-restore suites spent about 1.5 h reading
  every apparent byte of each shadow copy; the copy now walks data
  extents. CCL buffers output under redirect too, so a frozen log is a
  hang only once the process's CPU time stops moving.
- **Read the check count, not the exit code.** ECL once segfaulted
  mid-suite, printed no FiveAM summary and exited 0 (#430); a lane
  driver treats a missing `Did N checks` line as a failure.

## Test-writing traps

Recorded from a private notes store (GH #398); CLAUDE.md holds the
engine traps, these are the ones a test author meets.

- **A `with-*` test macro that splices its body after another form
  breaks a leading `(declare (ignore ...))`** in that body: the declare
  is no longer at the head of a body. Wrap the spliced body in
  `(locally ,@body)`.
- **Drive the suite so its exit status survives.** The runners quit
  through `uiop:quit` with the code (`tests/run-suite.sh`); a shell that
  pipes SBCL's output (`sbcl ... | tee log`) reports the pipe's status,
  not SBCL's, unless `set -o pipefail` is on. CI gates on that status.
- **Never call `continue` from a test's handler.** Where the engine
  offers no such restart, SBCL's own for `--load` and `--eval` is
  taken: the rest of the script is skipped, no summary prints and the
  status is 0. Ask for a restart by its own name with `invoke-restart`
  (`%pk-apply-unrecorded`, `tests/peer-recovery-tests.lisp`).
  `tests/run-suite.sh` exits 3 when a run ends without a verdict; the
  other runners do not yet (#10117).
- **A test cannot cut the power, and cannot see a flush.** For a power
  loss, copy a store's directory while the store is open
  (`graph-db::%copy-directory-tree`) and open the copy under another
  boot identity (`with-cj-boot`, `tests/count-journal-tests.lisp`;
  `with-sfl-copy`, `tests/store-flush-tests.lisp`): its marker then
  reads as `:power-loss`. For a flush, swap the two primitives every
  flush goes through, `%posix-fsync-file` and `%posix-fsync-directory`
  (`with-flushes-recorded`, `with-failing-flush`, `%sfl-events` in
  `tests/store-flush-tests.lisp`), and assert on the order of what was
  flushed, renamed and deleted (#10118).
- **Every test system runs with the engine's tripwire on**
  (`graph-db::*gate-tripwire*`, set by `tests/scratch.lisp`; #10119).
  A thread that enters a store's gate (`with-store-gate`) while it
  holds one of that store's locks signals `gate-order-error`, whether
  or not a checkpoint is being taken: a test that takes the manager's
  lock, the schema's or a peer's by hand and then calls a writer
  enters the gate first, as the engine's callers do
  (`a-close-writes-what-was-recorded-while-it-waited`,
  `tests/peer-recovery-tests.lisp`). While a checkpoint copies a
  store, a write to one of its held files signals `gate-passed-error`,
  in the writer where `mmap.lisp` or a whole-file writer sees it, and
  at the checkpoint otherwise, by a fingerprint of the files before
  and after. A new writer of a store's file gets a `gate-holds-` test
  (`%sg-held-p`, `tests/store-gate-tests.lisp`), and
  `checkpoints-under-every-writer` (`tests/checkpoint-tests.lisp`)
  runs the writers against checkpoints. The benches turn the switch
  off for their run (`with-gate-tripwire-off`, `tests/perf/suite.lisp`):
  do not call a bench's entry point from a test, it deletes the run's
  scratch.
- **A power loss is a copy, damaged, opened in another boot.** Copy
  the store's directory while the store is open, damage the copy's
  held files (`%rst-tear`, `%rst-zero`, `%rst-cut`), and open it with
  `:if-not-closed :recover` under `with-cj-boot` with another
  identity: the open restores it from its checkpoint (#10120;
  `with-rst-store`, `with-rst-power-loss` in
  `tests/store-restore-tests.lisp`). The open of a copy closes the
  store of the same name, so take every copy of a test from the first
  one (`%rst-left`). To cut a restore where a power loss would come,
  copy the directory from `graph-db::*restore-cut*` and leave by
  `throw` (`%rst-cut-restore`).
- **`restore-model-suite` runs a store against a model** through
  commits, checkpoints, kills and made-up power losses drawn from a
  seed, on disk and in memory (`tests/restore-model-tests.lisp`,
  #10120): after every open, every fiftieth step and the last, the
  store holds what was committed, and that alone. It has no edges,
  indexes or peers, and its log does not roll. A failure names its seed and steps;
  `tests/restore-model-run.sh SEED STEPS` runs that one again, or a
  longer one.
- **A checkpoint is read by opening a copy of it**: copy
  `checkpoints/<id>/` aside, close the
  store, write a marker into the copy and open it with
  `:if-not-closed :recover` under the store's own name (`%ck-open`,
  `with-ck-copy`). To cut a checkpoint where a kill would come, copy
  the store's directory from `graph-db::*checkpoint-cut*` and leave by
  `throw` (`%ck-cut-at`): the throw alone runs the engine's cleanup,
  which a kill does not.
- **ECL's `random` is deterministic per process:** two runs draw the
  same sequence, so a test that relies on random keys differing between
  processes must seed `*random-state*` itself.

## Running a test system's test-op

`tests/run-system-tests.sh SYSTEM...` runs each named system's
`test-op` in its own fresh SBCL with the 16 GB heap, against this
checkout (`CL_SOURCE_REGISTRY`), and exits non-zero when any fails, or
runs no checks: ASDF passes a system without tests in silence. One
image per system, as CI runs them: a suite's schema registers functors
another suite's tripwire counts (the GUI's pinned functor inventory).

```
tests/run-system-tests.sh graph-db/query-test graph-db/gui-test
```

It is the verify command a worker runs for a unit that touches those
systems; `tests/run-suite.sh` is for one FiveAM suite of `graph-db/test`.

## The GUI page's driver is outside the FiveAM matrix

`tests/gui/run-page-drive.sh [SHOT-DIR]` clicks through the GUI's real
page in a headless browser (GH #580, #581, #582). The GUI suite drives the
routes; this drives the page: `tests/gui/page/server.lisp` serves a
scratch system of three graphs from SBCL, and `tests/gui/page/drive.mjs`
(node 22, no package) speaks the DevTools protocol to a Chromium
headless shell. Its checks are in `checks-sidebar.mjs`,
`checks-explorer.mjs`, `checks-node.mjs`, `checks-frame.mjs`,
`checks-find.mjs` and `checks-address.mjs`, run in that order.
`DRIVE_ONLY=node,address` runs the named groups alone (`sidebar`,
`explorer`, `node`, `frame`, `find`, `address`), for a loop on one
file; the checks of the whole run are then left out, and the run says
so. It exits 0 when every check passed, 1 when one failed, the page
logged an error or the run was stopped, and 2 when node, SBCL, the
browser or the other host is missing. `CHROME` names the browser, which
opens no window, a whole Chrome included; the default is the newest
headless shell in Playwright's cache, and on Windows the installed Chrome
or Edge.

The server and the browser may be on two hosts (#10012), as on Windows
without node. With these set, the server runs here, and node and the
browser on the other host, which reaches the server's two ports through
an ssh tunnel under the same numbers:

```sh
export ON_HOST=me@linux ON_HOST_TREE=/path/to/the/same/commit
tests/gui/run-page-drive.sh [SHOT-DIR]    # the pictures come back here
```

It needs an ssh key that works without a password, and there node 22 on
the `PATH` of a login shell, a headless shell, and a checkout of the same
commit. `CHROME` then names the browser there. `DRIVE_AT="PORT PORT"`
drives a server of `page/server.lisp` that is running already, at `/` and
at `/gui/`; it is what the far end uses.

- **A check's name begins with what it covers:** the function numbers
  of `docs/gui-explorer-functions.md` (`R2`, `C7`) or a section of the
  rework's design (`3.2`). The last check fails when a number of the
  list has none, so a new function needs a check.
- **The mouse does what a person's does:** a click lands where the
  thing is drawn and fails when something covers it. The canvas is
  reached through cytoscape's own registration on its container; the
  page exposes nothing for the driver.
- **A wait is a condition with a time limit.** A check that reads the
  page before an answer has come passes on a broken page: the pick's
  survival of a refresh did, until it waited for the roster's answer.
  And it fails on a sound page when the server is far: three did, 190 ms
  away (#10012). A run with `ON_HOST` finds such a check.
- **Each check was seen to fail** with the line it protects broken.
  When adding one, break the page and watch it fail before trusting
  it.
- **The scratch server reads 40 ids a step,** where the server's own
  step is 10,000, so the library's 130 nodes take a list, an index's
  walk and a read several steps each (`*drive-read-step*`).
- **A node is seeded through Find by its id** (`h.seed`: found, then
  "Add these 1 to canvas", then Find folded), which opens nothing;
  `h.read` asks for it by its row, which selects it and opens it.
- **A check stands on its own setup.** One that used a row found by
  an earlier check stopped the whole run when that check failed, and
  hid the checks after it.
- **Breaks are tried apart.** Two breaks in one run can hide each
  other: with the address's request sending no names, junk kept
  under `names` was never read, and the check for it passed.
- **Two clicks may be a double click.** The canvas's library calls
  any two clicks within a quarter of a second a double click, and the
  driver's clicks are sometimes that close and sometimes not. The
  page now asks that both be on the same node; the check for it
  widens the quarter second, so that it does not pass by being slow.
- **Ids differ from run to run,** and with them the order a
  neighbourhood arrives in and the picture the layout makes. A bound
  on how far a node moved passed for most orders and failed for one;
  a check on the canvas bounds what does not depend on the order.
- **A node near a panel's edge is not "in view".** A check that an
  expansion leaves the view alone first puts its node in the middle
  of the part no panel covers.
- **Commit before breaking a line.** A break is undone by a checkout
  from the last commit, which takes an uncommitted edit of the same
  file with it.
- **A break that fails no check** is a line to remove or a check to
  write: a guard on a group's late answer went, because the answer
  lands in a part of the page already thrown away.
- **The library has one value that is an object** (a stamp's `ink`),
  and Central's 120 edges of one kind are the node with more edges
  than a page: a group's 20, a kind's 100 (three requests at this
  server's step of 40) and an expansion's 100.
- **CI does not run it:** the runners have no browser. It takes about
  two minutes; run it before handing over a change under
  `gui/static/`.
