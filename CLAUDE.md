# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

VivaceGraph (`graph-db`) is an ACID-compliant object graph database written in pure Common Lisp, taking design inspiration from CouchDB, neo4j and AllegroGraph. It supports user-defined indexes, map-reduce views, master/slave replication, and a Prolog-like query language. The on-disk store is built from scratch on memory-mapped files — there is no external storage engine.

Supported implementations: SBCL (>= 1.045), Clozure CL (CCL; Linux x86_64 only — see below), ECL (>= 26.5.5, as the README says; the main, rules and query suites ran green on 26.5.5 on Linux x86-64 at d296c58, 2026-12-03, the first whole main-suite run there since #495 appeared; macOS arm64 was last run whole at the 5.1.0 gate, #497), and LispWorks. CCL is usable on Linux but **not on Apple-Silicon macOS**: the Clozure ARM64 port has been stalled for ~5 years, and macOS support for Intel (x86_64) binaries is nearly gone, so there is no working CCL on an M-series Mac (development here is on an M3). On Apple Silicon, develop/test with SBCL or ECL; reach for CCL only on Linux. Code is heavily conditionalized with `#+sbcl` / `#+ccl` / `#+ecl` / `#+lispworks` reader macros — when editing low-level code (locks, MOP, mmap, hash tables) you usually must handle all four. ECL has its own gotchas worth knowing before touching that code: it has no custom hash-table tests (use `equalp`, never `:test`/`:hash-function`), cl-store can't serialize structs without the shim in `cl-store-ecl.lisp`, `defstruct` makes a setf *expander* but no `(setf accessor)` function, and any per-impl reader-conditional that wraps a value or a macro `,@body` must include an `#+ecl` branch or the form silently becomes empty; its `find-package` faults while another thread is in `delete-package`, so nothing deletes a package at run time there (#498); and it does not survive a non-local exit from a frame stack overflow, which a recursion about 2,000 deep reaches (#495). CCL's own: a file stream is private to the thread that opened it unless opened with `:sharing :lock`, so a stream another thread writes or flushes needs it (#315); its fixnum is 60 bits, ECL's 61, SBCL's 62 (#424); a second `join-thread` on a finished thread blocks forever, so guard a repeat join with `thread-alive-p` (#433); it runs with float traps off, so an overflow returns an infinity instead of signalling: check the result, not only `arithmetic-error` (`%in-range`, #533).

## Loading, building, running

This is an ASDF system loaded through Quicklisp; there is no separate build step.

```lisp
(ql:quickload :graph-db)   ; compile + load the whole system
(in-package :graph-db)
```

Dependencies (bordeaux-threads, alexandria, cffi, uuid, cl-store, hunchentoot, ningle, clack, log4cl, usocket, etc.) must be resolvable by Quicklisp/ASDF. `cffi` means a working C toolchain is required (the mmap layer binds `mmap`/`munmap`). `posix.lisp` hand-rolls the POSIX calls the embeddable core needs via raw CFFI, replacing an earlier `osicat` dependency there — `osicat` ships a C grovel/wrapper that complicated cross-compilation, so it survives only in the ad-hoc `test-lhash.lisp` REPL exercise, not the loaded system.

**Component load order matters.** `graph-db.asd` encodes a strict dependency chain from the storage primitives up to the query/REST layers; if you add a file, place it in the right position and declare its `:depends-on`.

`examples/example.lisp` is the canonical end-to-end walkthrough (schema definition → views → ordered/unique/vector indexes → transactional inserts → queries → spatial) and is the best starting point for understanding the public API. `examples/example-spacetime.lisp` walks the spacetime claim subsystem; `examples/runtime-schema-example.lisp` documents runtime-defined types (it is documentation, not loadable). Both loadable examples are smoke-tested by `tests/load-examples.sh`, which loads each in a fresh image with a private scratch directory (`GRAPH_DB_EXAMPLE_ROOT`, which the examples honour; `/var/tmp/` by hand); CI runs it on every push (#417).

`docs/codebase-notes.md` is the short version for writing code here: the core idioms, the efficient choice for each common access and its cost, and links to the traps. A test keeps every name it gives true.

`docs/vivace-graph-v3-doc.org` is a full developer's manual (storage engine, object model, transactions, Prolog queries, views, REST, replication, backup/recovery, API reference). Originally written by Gwang-Jin Kim (@gwangjinkim) and adopted into this repo; keep it in sync when behavior changes.

## Tests

**There IS an automated test framework** — FiveAM, 306 `.lisp` files across `tests/`
and its subdirectories, in thirteen test systems (`graph-db/test`,
`/fast-test`, `/query-test`, `/rules-test`, `/spacetime-test`,
`/algorithms-test`, `/geos-test`, `/gui-test`, `/concurrency-test`,
`/acid-test`, `/stress-test`, `/concurrent-stress-test`, `/perf-test`;
`tests/README.md`): **23,690 checks** in the nine suites CI runs, as of
2026-12-03 (run 47153982556; `docs/ci.md`). Run a suite through ASDF:

```
(asdf:test-system :graph-db)              ; the main suite
(asdf:test-system :graph-db/concurrency-test)
(asdf:test-system :graph-db/acid-test)
(asdf:test-system :graph-db/stress-test)
```

**Read the coverage of what you changed before a handoff** (Kevin,
2026-12-10, #601). `tests/coverage.sh` runs a test system under SBCL's
sb-cover (the main suite by default); `tests/coverage-report.py changed
DIR BASE` then lists, on the lines a branch changed, the forms no test
ran and the branches taken one way. Each line it lists gets a test, or
a reason in the handoff. CI publishes the main suite's report nightly
(`docs/ci.md`, "Coverage"). Coverage shows code that never ran; it
cannot show a path that has no code. So also list every way into the
behaviour (each declaration form, backend, role, and make, open,
replay or migrate path) and test each twin of a fix: #598, #599, #600
and #602 were untested twins of tested paths (`tests/README.md`,
"Coverage").

The GUI's page has a driver of its own, outside FiveAM and outside CI:
`tests/gui/run-page-drive.sh` clicks through the real page in a
headless browser (`tests/README.md`). Run it before handing over a
change under `gui/static/`.

**The runners pass `--dynamic-space-size 16384` (CI: 12288); the main suite no longer
needs it.** It passes at 1024 and at 4096, with 0.12 GiB in use after a collection at most
(measured 2026-12-03, `tests/README.md`; #530). The eager type index that once exhausted
the default heap went in 4.0.0. The other suites have not been measured at a small heap.

Three traps when running tests here:

- **Don't `fiveam:run!` a suite directly.** Its fixture setup lives in the
  test system's `:perform`, which binds `graph-db::*system-directory*` and
  `graph-db::*type-registry*`; without it every test fails at `make-graph`
  with `SYSTEM-DIRECTORY-REQUIRED`. To iterate on one suite, `tests/run-suite.sh SUITE`;
  on one test of the rules suite, `tests/rules/run-test.sh TEST-NAME`.
- **The node cache hides identity bugs.** While it is on, two lookups of
  one node return the same object, so `eq`, `eql` or `equal` on nodes, ids
  or CLOS-valued slots passes by accident. A test that depends on two
  lookups agreeing binds `graph-db::*cache-enabled*` to nil (house style:
  `tests/multi-graph-tests.lisp`, `tests/skip-list-tests.lisp`).
- **One FASL cache per checkout.** Two SBCL builds of the same tree at once
  corrupt `~/.cache/common-lisp/sbcl-*/<checkout>/`, and so can a FASL left
  from breaking and restoring a file; a correct tree then reports red. If
  the check *count* changes, not just the pass/fail split, delete that
  directory and rebuild. During a red/green loop run only the tests under
  test: CI runs the full suite on every push (`docs/ci.md`).

Two perf measurement systems coexist — `tests/perf/` (throughput trends, "did it
get slower?") vs `profiling/` ("why is it slow?" — sprof/sb-profile harness).
The split and how to run each is Chapter 19 of `docs/vivace-graph-v3-doc.org`;
regression checking (per-host/per-generation baselines, `check-perf`) is
documented in `docs/perf-baselines.md`.

Each `test-op` errors on failure, so they are safe to gate on. Run the main suite before
committing an engine change; the app that consumes this engine has its own 5115-check suite
that will not catch a defect in here.

⚠ **This line said "there is no automated test framework" until 2026-08-08, long after the
suites existed.** The consuming app's CLAUDE.md records the same false claim propagating
into five documents and costing a feature its verification. Correct stale facts *here*, at
the source, not only in whatever tripped over them.

The older ad-hoc REPL exercises still exist alongside the suites:

- `test.lisp` — allocator/mmap exercises (`test-bins`, `test-alloc`) and vertex/edge stress tests (`vertex-test`, `edge-test`, `stress-test`); creates a graph under `/var/tmp/graph/`.
- `test-lhash.lisp` — linear-hash benchmarks and `sb-profile` profiling helpers (SBCL-only).
- `test-mop.lisp`, `xach-test.lisp` — focused experiments.

To run one, e.g.:

```lisp
(ql:quickload :graph-db) (in-package :graph-db)
(test-alloc)
```

Scratch locations differ between the two generations of tests:

- **FiveAM suites** put all scratch under one per-run parent,
  `$TMPDIR/graph-db-test-run-<tag>/` (shared `graph-db/test-scratch` system,
  GH #214). Each runner deletes its parent on exit, and suite start sweeps the
  temp root for scratch older than 24 hours (a whitelist of `graph-db-*`,
  `gda-*`, `vgseg-*`, `vgquery-*` name prefixes; symlinks skipped) — so stale
  trees from killed runs clean themselves up. Manual cleanup if ever needed —
  note these globs are broader than the sweep's exact whitelist, so check
  nothing else of yours matches first:
  `rm -rf ${TMPDIR:-/tmp}/graph-db-* ${TMPDIR:-/tmp}/gda-*
  ${TMPDIR:-/tmp}/vgseg-* ${TMPDIR:-/tmp}/vgquery-*`.
- **The ad-hoc REPL exercises above** write scratch databases under
  `/var/tmp/` (e.g. `/var/tmp/graph/`); clean those up between runs if state
  seems stale — nothing sweeps them.

## Working in this repo

- **Push to `experiment` in batches.** Each push runs the full suite on the
  self-hosted CI runners (about 35 minutes, plus queue), so let several
  finished units ride one push. Run the affected subsystem's suite locally
  before each commit, read CI's verdict with `forge run list` (`docs/ci.md`),
  and never run the full suite by hand.
- **PRs merge into `experiment`, but the default branch is `master`,** so
  `Closes #N` in a PR body never fires: close the issue by hand with the
  landing SHA (PR #393). **A PR's green check is the fast tier**: the
  slow suites run only on the push after the merge, so read that run
  (`forge run list --branch experiment`) before calling the unit landed;
  two merges sat red for a day unread (#453).
- **A worktree loads the main checkout's code** unless told otherwise:
  Quicklisp's `local-projects` links `graph-db.asd` to the main checkout. In
  an image started in a `.worktrees/` tree, first run
  `(asdf:initialize-source-registry '(:source-registry (:tree "<worktree>/")
  :inherit-configuration))`. Register the main checkout with `:directory`,
  not `:tree`, or the nested worktrees' `.asd` files get picked up
  (`tests/README.md`).
- **No host names in this public repo** (Kevin, 2026-12-03): not in docs,
  the CHANGELOG, specs, perf reports or their file names, comments, issues
  or commit messages. Say what the machine is, or use its alias once #523's
  host-name unit lands (`docs/superpowers/specs/2026-12-03-website-design.md`,
  "Host names"). Older text is being cleaned under #523. Before a push,
  `git ls-files | xargs grep -l "$(hostname -s)"` prints nothing: a perf
  report made at a commit older than #525 carries the name twice, in its
  header and in its data form, and one went out with the second (5ca563f).
- **A change to `linear-hash.lisp` gets extra care** (Kevin,
  2026-12-06): it has been stable and fast for a long time. Before
  calling one ready, hand him the diff of that file alone, inserts,
  reads and removals timed before and after by turns, and the main
  suite's verdict on the final commit. An open must leave a store's
  files as they were: `migrate-graph`'s test fingerprints them (#543).
- **Audit the callers before changing what an API answers** (Kevin,
  2026-12-14). Before a fix changes the results of an existing
  function or Prolog functor, look for code that depends on today's
  answer. Search every branch of the Lisp repos checked out here, fresh
  clones of the private consumers, and GitHub's code search. Also check
  where guarded Prolog lets a person or an agent write the call. Post
  the findings on the issue before the code changes (#625's audit).
- **Linux is the production target, macOS second, Windows last**
  (Kevin, 2026-12-24). A choice that trades durability or correctness
  against speed is decided on the production host's numbers
  (`linux-xeon-1` in `docs/perf-baselines.md`), with each candidate
  measured there and on a second machine, and with how other
  databases do it, before it is put to him (#10051, #10085).
- **ECL is not release-gating.** Verify on SBCL, catch ECL up in dedicated
  sessions, and say when it was skipped. Support stays: don't remove
  `#+ecl` arms. ECL's default GC heap cap (4 GB) is below what the suites
  need (`STORAGE-EXHAUSTED`); raise it early with
  `(ext:set-limit 'ext:heap-size 0)`.
- **The engine runs on Windows too (SBCL), and no CI host sees a break
  there** (#10003). A function added to `posix.lisp` needs its twin of the
  same name in `win32.lisp` or `win32-map.lisp`. Windows refuses to rename
  or delete a file that a Lisp stream has open: close it first, and delete
  a store's files with `%delete-file`. usocket's wait misses input there:
  use `wait-for-socket`. After a change to files, locks, mapping or
  sockets run the suites it touches with `tests/windows.sh` on a Windows
  host; without one at hand, say so in the handoff. `docs/windows.md` has
  the rest.
- **Engine traps:**
  - a special variable that an earlier-compiled file binds must be
    `defvar`ed in `globals.lisp` or earlier in `graph-db.asd`'s chain; a
    later `defvar` leaves those bindings lexical and silently inert
    (`*record-reads*`, GH #92); `tests/check-build-warnings.sh` fails on
    the undefined-variable warning that announces one, and CI runs it
    (#439);
  - FiveAM test names are symbols, and a suite's files share one package
    (`graph-db/test`, `graph-db/rules-test`), so a reused name silently
    replaces the first test, and a reused helper `defun` or
    `defparameter` replaces the first definition the same way: grep the
    suite's directory before naming either (90de8e8; a `reaches` helper
    in `tests/rules/forward-tests.lisp` broke 13 fixpoint tests,
    2026-11-05);
  - a test that swaps an engine function with `(setf fdefinition)` needs it
    declaimed `notinline`, or ECL compiles same-file calls directly and the
    swap never fires (`mmap.lisp`, 2277ee8);
  - a path in a string is one of two things, and they differ where a
    folder's name holds `[`, `*` or, on Windows, `^`: a Lisp namestring,
    for `open`, `probe-file` and `%delete-file`, or the system's own
    string, for the `%posix-*` calls, which take a string as it is
    (`%native-path`). Hand Lisp's functions a pathname
    (`%store-file`, `store-flush.lisp`) and the system a pathname or
    a native string; a `format ~A` of a location is a Lisp namestring
    (#10118's review; `tests/store-files-tests.lisp` has the folders,
    on Windows alone);
  - a writer of a store's file enters the store's gate
    (`with-store-gate`, `store-gate.lisp`) before the manager's lock
    and before the lock of the structure it writes: a checkpoint
    (`checkpoint-graph`, `checkpoint.lisp`) closes the gate to copy
    the files, and a thread that waited there with a lock in hand
    would stop the store's readers. The test systems run with
    `*gate-tripwire*` on: the wrong order signals `gate-order-error`
    in any suite, and a write that no gate holds signals
    `gate-passed-error` while a checkpoint copies. A new writer gets
    a `gate-holds-` test (`tests/store-gate-tests.lisp`); a read must
    not write a store's file at all (#10119; `docs/codebase-notes.md`,
    "A new writer of a store's file");
  - a change of a store's files that no log record says and no open
    does again is lost by a restore from an older checkpoint: it runs
    under `with-unlogged-change` (`store-gate.lisp`), which counts it
    and ends it with a checkpoint in a store that has one, as
    `reset-vector-segment`,
    `delete-view` and a dump's `replay` do; and a file that records
    what is in no log goes on `*unheld-names*` and is flushed at each
    write, as `policy.dat` is (#10120; the manual's "The restore at
    an open");
  - a test reads every engine file for a delete, rename or copy by
    Lisp's or UIOP's own function (`store-deletes-go-through-one-
    function`, `posix-suite`): a new engine file, or a new delete in
    one, is not done until `posix-suite` has run on it (#10119's
    merge went red on `checkpoint.lisp`);
  - its twin reads every test file for a folder deleted by UIOP's
    function (`tests-delete-folders-through-one-function`,
    `scratch-cleanup-suite`): a test deletes one with
    `%delete-temp-directory`; and before a handoff, run
    `tests/check-build-warnings.sh` (CI's first step: #10128's merge
    went red there, on a variable read by a file compiled before the
    one that defined it), the two suites that read the sources, and
    every suite whose tests call a function the branch changed
    (`git grep -l NAME tests/`): #10120's merge went red on this and
    on `commit-plan-suite`, which drops a view inside a commit;
  - a test that opens a store in a temporary folder closes it before
    the folder goes: a close after that fails, `ignore-errors` hides
    it, and the store's twenty files stay open until macOS's limit
    stops the suites that follow (`with-rst-copy` and `with-ck-copy`
    close what is open under their copy; #10120, CI run 114);
  - macOS says that a file some process has mapped has no holes
    (`SEEK_HOLE` answers the file's end, to any process), so a copy
    of a running store's file reads all of its reservation there: a
    checkpoint clones its files instead (`%posix-clonefile`, after
    `sync-mapped-files-under`), and anything else that copies a
    mapped file on macOS pays for the whole length (#10128);
  - a test cannot cut the power: it copies a store's directory while
    the store is open and opens the copy under another boot identity
    (`with-cj-boot`; `with-sfl-copy` in `tests/store-flush-tests.lisp`;
    with damage and a restore, `with-rst-power-loss` in
    `tests/store-restore-tests.lisp`, #10120),
    and it sees a flush only by swapping `%posix-fsync-file` and
    `%posix-fsync-directory` (`with-flushes-recorded`, #10118);
  - a test that fabricates a crash of a store on disk leaves its last
    commit's record above the mark (`leave-last-commit-to-replay`,
    `tests/suite.lisp`), or copies the store where the kill would come
    (`graph-db::%copy-directory-tree`), and so does one of a memory
    graph (`%ml-crash`, `tests/memory-log-tests.lisp`); the `.txn` file
    tricks (a kept `.committed` file renamed back) work only on a
    store made under `graph-db::*commits-to-files-p*`, on disk or in
    memory, as an engine before the commit log made it: that is how
    the tests get an older engine's store (#10078, #10079);
  - release 5.3.1 and before left an empty `tx/replication-*.log` in
    every store it opened, a plain one's too: a rule that reads a
    store's files for what an older engine did there is tested on a
    plain store's as well as a master's (#10114; `%fd-age` in
    `tests/commit-feed-tests.lisp` makes a master's only);
  - a store's log lets go of segments from a thread of its own
    (`retire-log`, #10080): a test that counts a store's segments or
    reads its log waits for that, or calls `graph-db::retire-log`
    itself; one that needs segments to go gives the store
    `:log-keep-size 0` and sets `graph-db::*log-segment-size*` for
    every thread (`%tl-with`), since a master keeps its whole log by
    default and a hub 256 MiB; a plain store's open leaves its log
    empty, so a check of what a kill left reads a copy of `tx/`
    (`ck-log-as-left`, `tests/commit-kill.lisp`);
  - one image cannot hold a master and its slave, or a hub and its
    device: a test puts a socket or a stub in the other's place
    (`tests/commit-feed-tests.lisp`, `tests/peer-feed-tests.lisp`), and
    `tests/replication-runs.sh` runs the real pairs;
  - the peer replication wire (`serialize.lisp`'s tag-length-value encoding
    with its tags in `globals.lisp`, the packet framing, the node-head
    layout and the plist handshake) is a frozen contract that non-Lisp
    peers decode byte for byte. Change it only with a
    `*peer-protocol-version*` bump agreed with its consumers (manual Ch16,
    PR #217).

## Architecture

The figures are in `docs/architecture.md`: the systems and the core's
layers in load order, the process and what it talks to, every file of a
graph directory, the claim model, the threads and locks, and the commit
path. Each cites the lines it was drawn from, and it is kept true at
every `/wrap` (the `diagrams` skill). The short version:

- **A dozen systems, one engine.** `graph-db/core` is the embeddable
  engine: 87 files in one `:serial` chain in `graph-db.asd`. In load
  order: the storage primitives (`mmap.lisp`, `posix.lisp`,
  `store-flush.lisp`, `store-gate.lisp`, `tried-lock.lisp`, `crc32c.lisp`, `buffer-pool.lisp`, `serialize.lisp`, `pcons.lisp`), the registries
  every graph of a system directory shares (`system-clock.lisp`,
  `type-registry.lisp`, `store-registry.lisp`, `type-occupancy.lisp`),
  the on-disk collections (`linear-hash.lisp`, `allocator.lisp`,
  `segment.lisp`, `skip-list.lisp`, `mem-skip-list.lisp`,
  `bplus-tree.lisp`, `spatial-index.lisp`, `index-list.lisp`), the graph
  indexes (`ve-index.lisp`, `vev-index.lisp`, `type-index.lisp`), the
  graph model (`graph-class.lisp`/`graph.lisp` with the `graph`,
  `master-graph`, `slave-graph` and `peer-graph` classes, and
  `memory-graph` in `memory-graph.lisp`; `schema.lisp`, the MOP node
  files, `views.lisp`), transactions (`transactions.lisp`: OCC with
  read-set/write-set validation and retry, `*maximum-transaction-attempts*`
  then the exclusive lock; `commit-log.lisp`, loaded before it, is a
  store's one append-only log, flushed before a commit returns, and
  what its slaves and devices are sent from, #10077, #10078; its own
  thread lets go of the segments that the store and its readers no
  longer need, #10080; `checkpoint.lisp`, after it, takes a whole copy
  of a store's files with its writers held, #10119), on-disk logging, backup and recovery
  (`transaction-restore.lisp`, `transaction-log-streaming.lisp`,
  `shadow-store.lisp`, `system-restore.lisp`, `backup.lisp`,
  `replication.lisp`, `txn-log.lisp`; none of them opens a socket), the
  Prolog engine (`functor.lisp`, `prologc.lisp`, `prolog-functors.lisp`;
  `select` / `select-flat` / `select-one` / `do-query`), and the
  constraint and index files (`unique-constraint.lisp`, `index.lisp`,
  `count-index.lisp`, `count-journal.lisp`, `value-constraint.lisp`,
  `cardinality.lisp`, `domain-range.lisp`, `disjointness.lisp`).
- **Everything else is an add-on, loaded on request:**
  `graph-db/replication` (the socket transport, `transaction-streaming.lisp`
  and `peer-streaming.lisp`, with `peer-merge.lisp` and
  `peer-disclosure.lisp`), `/query` (the guarded
  DSL and the compiled-query cache), `/spacetime` (claims), `/rules`
  (forward rules over claims), `/algorithms`, `/geos`, `/gui`
  (`start-gui`/`stop-gui`, GH #269), and `graph-db` itself: the core plus
  replication, query and `rest.lisp` (`start-rest` / `stop-rest` /
  `def-rest-procedure`). The add-ons write into the `graph-db` package and
  plug into the core through its commit validators and after-commit hooks.
- **The Lisp traversal API lives with the node files:** `map-vertices` in
  `vertex.lisp`, `map-edges` and `outgoing-edges` in `edge.lisp`, the
  walker in `traverse.lisp`. `interface.lisp` is the write API (`save`,
  `mark-deleted`, `copy`).
- **`mmap.lisp`'s SEGV-retry `:around` methods** are on `set-byte`,
  `set-word` and `set-bytes`, and try a faulting write again at most
  `*mmap-fault-retries*` times before the fault signals (#619);
  `get-byte` is plain.

### On-disk layout

Each graph is a directory; the table under "On disk" in
`docs/architecture.md` lists every file, who writes it and what points
where. In short: the two allocator regions `heap.dat` and `indexes.dat`;
the linear-hash directories `vertex/`, `edge/`, `ve-index-in/`,
`ve-index-out/` and `vev-index/`; the type-index files `vertex-index.dat`
and `edge-index.dat`; `schema.dat`, `views.dat` and the index sidecars;
`tx/` (the commit log, `log-*.vgl`; the `.txn` files and replication
logs an older engine left), `txn-log/` and `transaction-id.dat`, the
mark a replay goes by; the peer sidecars for a peer role;
`checkpoints/<id>/`, a whole copy of the files that
`checkpoint-graph` takes (#10119) and an open restores the store
from after a power loss (`store-restore.lisp`, #10120), with
`unlogged.dat` and `tx/unlogged`, the count of changes that have no
log record; and the `.dirty` marker. A memory graph has `graph.img`,
`tx/`, the sidecars and a `checkpoints/<position>/` of the
sidecars alone, and its replay goes by the image's position
(#10079); its image begins with eight octets that an engine before
the log refuses (#10080). The registries live outside it, in
`*system-directory*`.

**The `.dirty` file is the crash sentinel.** It is the first thing a make or an open writes, flushed, and a clean `close-graph` deletes it after flushing every file of the store (`store-flush.lisp`, #10118). It holds the boot's identity: `store-stop-kind` answers `:clean`, `:killed`, `:power-loss` (a marker of another boot: the files may be torn) or `:log-in-doubt`. If it exists when you call `open-graph`, the graph was not closed properly and `open-graph` signals `store-not-closed-cleanly-error`, unless it was given `:if-not-closed :recover`, which proceeds and recovers (#518; the caller vouches that no live process holds the store). After a power loss that open restores the store from its checkpoint and replays the log above it (`store-restored-warning`; `store-open-finding` says beforehand what it will find, #10120); a device's store too, whose replay makes a node that one of its own updates lacks and whose next sync is then a full one (`resync-needed.dat`, #10121); a store with no checkpoint that can be used is opened on its files with a `files-not-trusted-warning`, until a store takes checkpoints by itself (#10122). Otherwise recovery (`recover-transactions`, and possibly `snapshot`/`replay`) is by hand. Always `close-graph` to release mmaps and remove `.dirty`.

### Defining and using a graph (public API shape)

- Schema is defined with `def-vertex` / `def-edge` (CLOS-like, with typed slots; single inheritance by convention, though several parents are accepted), associated with a named graph. See `examples/example.lisp`.
- `def-view` defines secondary indexes; the `:map` lambda calls `yield`, and an optional `:reduce` lambda makes it a map-reduce view. Query views with `invoke-graph-view` / `map-view` / `map-reduced-view`.
- All mutations go through `with-transaction`. `make-<type>` constructors, `save`, `update-node`, `delete-node`/`mark-deleted` operate inside a transaction. A commit waits for a flush of its store's commit log before it returns, to a memory graph too (`:durability :flushed`, the default; `:strict`, `:relaxed`; #10077, #10079): a test or a bulk load that makes thousands of small commits and needs no power-loss guarantee can open its store with `:durability :relaxed`.
- `*graph*` is the dynamically-bound "current graph" used by most operations when no explicit graph is passed.

## Conventions / gotchas

- The compatibility note in `README.md` (2016-12-12) records a breaking change to the UUID/hash scheme: graphs created before commit `58f87d6` are incompatible and must be re-loaded via snapshot + `replay`.
- A store's outermost lock is its gate (`store-gate.lisp`, #10119): every writer of its files enters it before any other lock of the store, and a checkpoint closes it. Readers never take it.
- Concurrency uses bordeaux-threads plus a custom `rw-lock.lisp` (SBCL/LispWorks/ECL; CCL wraps its native `make-read-write-lock` in a reader gate in `utilities.lisp`, #118); per-view rw-locks are taken via `with-*-locked-view-group`. The per-class locks `schema.lisp` creates have macros (`with-write-locked-class` / `with-read-locked-class`) but no caller, and the transaction manager's lock is a recursive mutex, not an rw-lock (`transactions.lisp`; #503), which a thread tries for before it sleeps on it, on SBCL, and which is kept for a sleeper that was passed too often (`tried-lock.lisp`, #10056, #10063; a thread asleep on it waits on a semaphore, so SBCL's deadlock detector does not see it).
- Logging is log4cl (`log:info`, `log:error`, …); `examples/example.lisp` shows configuring it to `graph.log` under its scratch root (`/var/tmp/` by default).
