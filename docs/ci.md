# CI: the full suite runs itself

`.github/workflows/test.yml` runs the test suite (main, concurrency,
ACID, spacetime, query, rules, geos, algorithms, gui; 12GiB heap per
`tests/README.md`) on every push to `experiment` or `master` and on
pull requests.  A push runs all of it; a pull request runs the main
suite's fast tier and every other lane in full (see below).

- **The main suite is tiered** (GH #340).  Timing all 143 children of
  `graph-db-suite` on 2026-09-04 found three of them are **71% of the
  wall clock for 8% of the checks** -- `system-restore-suite` (706s),
  `detach-suite` (677s) and `type-id-width-suite` (174s), which build
  and tear down real on-disk stores at 2-5 seconds per check against
  0.13 for everything else.  So:
  - a **pull request** runs `graph-db/fast-test`, the same suite minus
    those three: ~10 minutes, 92% of the checks;
  - a **push to `experiment`** runs `graph-db` in full, ~36 minutes,
    and remains the gate `experiment -> master` promotion waits on.

  The list lives in `*slow-suites*` in `tests/suite.lisp`, beside the
  suites rather than in this workflow, so marking a new slow one is a
  one-line change there.  `run-tests` refuses a name that is not a
  child of `graph-db-suite`, so a suite renamed out from under the list
  fails loudly instead of quietly excluding nothing.

  What this trades: a regression only those three catch lands on
  `experiment` and is caught by the push run minutes later, rather than
  on the pull request.  #340 tracks making them fast enough to delete
  the tier.

  To re-measure, time each child of `graph-db-suite` individually --
  `fiveam:run` on each name from `(suite-children 'graph-db-suite)` --
  and compare the total against the step's own duration.

- **Runners are self-hosted** (personal-account runners are
  per-repo).  Primary: a Linux host, running as a dedicated user
  under a niced systemd --user unit (`gh-runner.service`) so
  interactive work and services always win contention.  Secondary:
  an arm64 mac lane, advisory only (`continue-on-error`) -- its
  value is the #218 class of bug, arm64-only failures.  It is its own
  workflow, `arm64.yml`, and runs on a push to `experiment` or
  `master`, never on a pull request; to run it on a branch before
  merging, `forge api
  repos/kraison/vivace-graph/actions/workflows/arm64.yml/dispatches -f
  ref=<branch>`, or "Run workflow" on Forgejo's Actions tab (the
  Linux suite is the same call with `test.yml`).
- **The habit this replaces**: running the 35-minute suite by hand
  on every change.  Local runs are the affected subsystem's suite;
  the push gets the full matrix; `experiment -> master` promotion
  waits for the green check.
- **One live run per ref**: the workflow sets `concurrency` with
  `cancel-in-progress`, keyed on the ref.  The runner is serial, so a
  superseded run does not just waste 40 minutes of its own -- it costs
  whatever is behind it that whole wait.  A fixup pushed to a PR now
  cancels that PR's earlier run instead of queueing behind it, and two
  merges landing close together leave one `experiment` run, the later
  one, which contains both.  Groups are per-ref, so a PR can cancel
  only its own earlier run.
  The cost: when merges land together, the earlier commit never gets a
  run of its own, so a red head does not say which merge broke it.
  Promotion is unaffected -- it gates on the head, which always runs.
  Re-run a cancelled commit from its run's page on Forgejo if you need
  to bisect (Forgejo has no API for a rerun).
- The runner neutralises quicklisp `local-projects` and pins the
  source registry to the workspace checkout plus
  `cl-temporal-extent` refreshed to master head each run (in
  `~/ci-deps-vivace-graph`, this runner's own dir -- shared-user
  checkouts race), so the tested tree is exactly the pushed tree
  against current deps, never a host pin (policy extended
  2026-09-01).
- **Each lane is its own `sbcl` process, and one tripwire depends
  on that**: `gui-tests.lisp`'s `prolog-functor-inventory-is-pinned`
  compares the registered Prolog functors against a hand-reviewed
  list, in both directions (GH #279).  `graph-db/gui` does not
  depend on `graph-db/rules`, so the rules functors are absent from
  the gui lane and the list must not name them -- but an image that
  loads both subsystems WILL trip it, with a message naming the
  rules functors (the `claim*` family, and since GH #388 the
  `instant*` comparisons).  That is the tripwire working: classify
  them, do not delete the check (`docs/rules.md`, GH #330).
  The same holds for `graph-db/spacetime`'s eight (`related/3`,
  `claimed/4`, `subject-of/2`, `subject-of/3`, `object-of/2`,
  `object-of/3`; GH #369; `producer-of/2`, `producer-of/3`; GH #646):
  absent from the gui lane, present in any
  image that loads spacetime beside the gui.  Since GH #372 the **main**
  lane loads `graph-db/spacetime` (and with it `cl-temporal-extent`)
  transitively -- `graph-db/test` load-depends on `graph-db/perf-test`
  for `perf/check-tests`, and that system's `bench-claim-linking` needs
  a claim family -- so the main lane needs those deps resolvable; it
  runs no gui test, so the inventory tripwire is unaffected.
- **The build must raise no full warning** (GH #439).  Before the
  suites, `tests/check-build-warnings.sh` compiles `graph-db`,
  `graph-db/spacetime`, `graph-db/rules`, `graph-db/gui` and
  `graph-db/algorithms-io` from a clean FASL cache in a fresh SBCL and
  fails on any `WARNING` from this tree that is not a `STYLE-WARNING`:
  an undefined variable or function, a type conflict, a redefinition.
  The suites load with warnings muted (`ql:quickload :silent t`), which
  is how an undefined-variable warning lived unseen from a333102 until
  a CCL lane found it (#435); an undefined *variable* is also the sign
  of CLAUDE.md's #92 trap, a special read or bound in a file compiled
  before its `defvar`.  Run it by hand after moving a file in
  `graph-db.asd`'s chain or adding a special: it takes about a minute.
- The geos lane needs `libgeos_c` on the runner host; the suite
  SKIPS (green) where it is absent, so a green geos lane on a
  bare host proves nothing -- keep the library installed.
- NOT in CI: the stress suites (`stress-test`,
  `concurrent-stress-test`; long, load-sensitive on a shared
  host) and `perf-test` (measurement, not pass/fail --
  `docs/perf-baselines.md`).  Run those deliberately.
- Fork PRs require approval before workflows run on these machines
  (repository default; do not relax it).

## Coverage

`.github/workflows/coverage.yml` runs the main suite, and the query,
spacetime and rules suites, under SBCL's sb-cover (`tests/coverage.sh`,
GH #601) nightly on `experiment`, and on demand: `forge api
repos/kraison/vivace-graph/actions/workflows/coverage.yml/dispatches -f
ref=<branch>`. Each suite runs in an image of its own
and has a report of its own: a file the main suite never loads, such
as `query/guard.lisp`, is measured by the suite that tests it. The
run's log holds each report's per-file table of expressions and
branches run (Forgejo discards a job's summary), and the reports,
browsable HTML, are its `coverage-report` artifact, kept 30 days. The
upload is Forgejo's fork of `upload-artifact`:
`actions/upload-artifact@v4` refuses any server but github.com
(kraison/infra#293). It does not run on every push: instrumented, the main suite
takes about 47 minutes against about 36, and on the serial runner that would double every
push's wait. A schedule runs the workflow as `master` holds it, so the
nightly run begins once a release carries the file.

A handoff reads the coverage of what it changed, from a local run
(`tests/README.md`, "Coverage"); the nightly report is the record of
the whole.

## Cutting a release

The flow, as 4.0.0 and 4.0.1 did it (GH #403):

1. Cut `release/X.Y` from `experiment`.
2. Run the validation matrix against the branch -- SBCL and ECL on macOS
   arm64 and Linux, CCL on Linux, every suite including
   `concurrent-stress` -- and fix on the branch, cherry-picking each fix
   to `experiment`. Classify every failure on the gate issue. Validate
   on a host with a current Quicklisp dist: a stale dist hides
   dependency rot. After an `rsync -a` of a tree, `touch` the sources,
   or ASDF serves stale FASLs.
3. Rename `## [Unreleased]` to `## [X.Y.Z] - date` and bump `:version`
   in every system of `graph-db.asd`. `## [Unreleased]` also appears in
   the CHANGELOG's preamble, so anchor the edit on the heading line.
4. `git fetch` and reset local `master` to `origin/master`, merge, and
   only then tag: push the tag after `master` has landed. In 4.0.0 a
   rejected merge push still pushed the tag.
5. Back-merge into `experiment` with a fresh `## [Unreleased]`.

Only `master` carries the `claude*.yml` workflows; the merge preserves
them. GitHub caps a release body at 125 KB, so the release notes are a
curated summary that links `CHANGELOG.md`.
