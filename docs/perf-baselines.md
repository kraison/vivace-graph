# Perf baselines and regression checks (GH #253)

The perf suite (`tests/perf/`, system `graph-db/perf-test`) is
measurement-only by default. This document is the ritual that turns its
reports into regression gates.

## Running the suite

```
sbcl --dynamic-space-size 16384
```

```lisp
(ql:quickload :graph-db/perf-test)
(graph-db/perf-test:run-perf :tag "my-tag")   ; :normal scale by default
```

`run-perf` writes a report file (path printed at the end) stamped with
tag, impl, scale, **suite generation** and the **host's alias**. The
alias is set with `VG_PERF_HOST`, or the first line of
`~/.config/vivace-graph/perf-host`; a machine with neither stamps
`unnamed-host`.

On a fresh host, make sure ASDF resolves `graph-db` to the intended
checkout (Quicklisp `local-projects` symlink, or push the repo dir onto
`asdf:*central-registry*`) and verify with
`(asdf:system-source-directory :graph-db)` before trusting a run.

## The stale-fasl rule (learned 2026-09-02)

**Never benchmark the incrementally-recompiled working checkout after a
heavy edit day.** ASDF's incremental rebuilds can leave a fasl set that
runs measurably slower than a clean build of the *same tree* — observed
at 2.4× on `prolog-is-a-scan` (27k vs 68k ops/s, four stable samples
each side), which burned an afternoon of bisecting before the clean
control exposed it. It is 3.0.0's `rsync -a` stale-fasl lesson in a new
costume. Before any measurement that will be compared or blessed: run
from a fresh `git worktree` (its own fasl namespace), or purge
`~/.cache/common-lisp/<impl>/<path-to-checkout>` and rebuild.

## The comparability rule

Never compare across suite generations or hosts (learned in the 3.0
A/B). `*perf-suite-generation*` in `tests/perf/suite.lisp` is bumped
whenever a change alters an existing bench's work or labels (adding a
new bench does not bump). Baselines are therefore per-host AND
per-generation files:

```
tests/perf/results/baseline-<host>-g<generation>.report
```

`<host>` here is the host's alias, not its host name (see above).

`check-perf` refuses to compare reports whose generation, host, or
scale differ — that is a setup mistake, not a perf result.

## Blessing a baseline

```lisp
(graph-db/perf-test:bless-perf-baseline "/path/to/run.report")
```

Copies the report to the blessed path above. It refuses a
wrong-generation or non-`:normal` report. Before blessing, eyeball the
candidate against historical norms (`results/` or the outgoing
baseline): a run whose early cells are anomalously *fast* — an
unusually idle host — makes a baseline every normal run fails against.
The g4 re-bless caught exactly this and blessed run 2 of 3 instead.

Blessing is deliberate: the new baseline file **must be committed via a reviewed diff**, never
automatically — re-blessing after an intentional perf change is part of
that change's review.

### The baselines

- **`linux-xen-1`**: a virtual server; SBCL's heap 16384 MB.
- **`windows-1`** (GH #10010): a laptop with an Intel Core i5-6300U (two
  cores, four threads), 8 GB of RAM and a 128 GB SSD, on mains power with
  the power plan "Balanced". SBCL 2.6.11, heap 2048 MB:

  ```
  sbcl --dynamic-space-size 2048
  ```

  Blessed 2026-12-25 at 8a975cd: the middle one of three runs by the
  geometric mean of the times, which are within 6% of each other. Single
  rows are not. The other two runs fail `check-perf` against it on 7 and
  20 of 162 rows; their reports are not kept. 134 rows are times. Of the
  81 whose fastest run is under a second, 41 differ by more than 15%
  between the runs, `v5scan-f10-s4` by 2.5 times; of the 53 longer ones,
  12 do, `insert-edges` by 1.5 times. The steady ones
  include `commit-per-op-Ntxn` and `concurrent-rw`, within 2%. So a failed
  row counts on this host only when it fails in each of three runs. The
  tolerances are not widened for it.
  `results/with-windows-linux-xen-1-eadb1da.report` is `linux-xen-1` with
  the same engine, for the table in `docs/windows.md`.

## Checking a run

```lisp
(graph-db/perf-test:check-perf "/path/to/run.report")
;; => (values pass-p failures), prints a per-label table
```

- Finds the blessed baseline for the report's host + generation
  (`:baseline` overrides explicitly).
- Per-label primary metric: `:us/commit`/`:us/edge` where recorded,
  else `:ops/s`, else `:bytes`, else `:seconds`. Throughput regresses
  on a drop, latency/bytes on a rise.
- Tolerance: `*perf-tolerance*` (15%) — generous on purpose; natural
  run-to-run variance at `:normal` scale is ~5–10% on most benches
  (see `variance.py`). Known-noisy labels get per-label overrides in
  `*perf-tolerance-overrides*` (seeded with the `v5scan-f0-*` /
  `v5scan-f10-*` rows, ~17–20% swing in the #252 evidence runs and
  the first bless/check pair) rather than widening the global band.
- A label in the baseline but missing from the run **fails** (a bench
  silently vanished); a new label not in the baseline is reported as
  "new, unbaselined", not a failure.
- Never signals on regression by default (measurement culture:
  report, don't crash); pass `:error-p t` for gating callers — a CLI
  gate wraps the resulting `perf-regression-error` into a nonzero
  exit code (e.g. `handler-case` → `(uiop:quit 1)`).
- If the candidate lost the baseline's primary metric, the next
  shared comparable metric is gated instead; a row sharing no
  comparable metric fails as `:metric-vanished`. `index-fullscan-eq`
  gates `:seconds` (its ~4 ops/s quantizes at 25% per step) via
  `*perf-primary-metric-overrides*`.

## Release ritual

Before cutting a release (the `experiment` → `master` merge + tag):

1. Fresh SBCL, `--dynamic-space-size 16384`, `run-perf` at `:normal`
   on the baseline host.
2. `check-perf` the report against the blessed baseline. A failure is
   either a real regression (fix it or record the accepted trade-off in
   the CHANGELOG) or an intentional change (re-bless — reviewed diff).
3. After a release that bumped the suite generation, run + bless a
   fresh baseline so the next cycle has one.

New benches added since the last bless show as "new, unbaselined" —
re-bless to adopt them.

(The perf-suite vs `profiling/` harness split is documented separately —
GH #255.)

## Cases with a reason of their own

- **`scan-in-tx` against `scan-committed`** (`bench-tx-scan`, GH #408).
  The same 200 adjacency scans, first inside the transaction that wrote
  1,000 edges, then after it commits. The gap is the own-write overlay:
  O(pending writes) per scan in this unit. First measurement, `linux-xen-1`, SBCL
  2.6.6, generation 5, 2026-10-29: 1,695 ops/s in the transaction
  against 5,263 committed (3.1×). If that ratio grows with the write set
  in a real workload, the fix is maintained per-transaction buckets
  behind the same overlay functions (spec 2026-10-29 §6), not a bigger
  scan.

- **The Prolog Engine 5.0 "before"** (`run-prolog-bench`, GH #45).
  `results/prolog-before-linux-xen-1-55240fd.report` is the third of three
  normal-scale runs on `linux-xen-1`, SBCL 2.6.6, generation 5, 2026-11-09, taken
  before any unit's code changed: 500 clause asserts at 16/s and 5,000
  bound-first-argument lookups at 50,000/s (#121); 500 repeated guarded
  shapes at 1,208/s (#376); a change-feed cursor over 20,000 claims in
  6.9 s (#392); 100 three-hop selects at 2,041/s and 100 Lisp BFS paths
  at 658/s (#123); and the recursive ring closure exhausting the control
  stack in 0.09 s with no solution (#122). Each unit reruns the same
  bench when it lands and posts both rows on its issue.
- **Unit 2, clause indexing, after** (#121):
  `results/prolog-after-u2-linux-xen-1-6e416f7.report`, same host, SBCL and
  generation, 2026-11-09, third of three runs. 500 asserts at 430/s
  (was 16/s; runs 1 and 2: 488/s, 289/s), 5,000 bound lookups at
  263,144/s (was 49,998/s); the new `clause-assert-10k` case asserts
  10,000 clauses in 19.6 s (510/s; runs 1 and 2: 25.3 s, 25.5 s) and
  answers 20,000 bound lookups at 192,298/s. An assert extends the
  previous immutable clause set (one bucket replaced, the rest shared)
  rather than rebuilding it, so the per-assert rate at 10,000 clauses
  matches the rate at 500. The dispatcher tail-calls its last
  candidate and a clause closure's body is its last form, so a
  tail-recursive rule keeps constant stack: a probe recursing 2,000,000
  deep passes on the unchanged engine and on this one, where a first
  version that read a cut flag after the clause block died at 7,000.
  `recursive-ring-closure` still exhausts the stack (its recursion
  runs inside edge-generator frames, not a tail call); it does so in
  0.065 s against 0.09 s before, a smaller frame per level, not a
  change of outcome. The other rows are unchanged within noise.
- **Unit 3, tracer and explain, after** (#124):
  `results/prolog-after-u3-linux-xen-1-d1b81b7.report`, same host, SBCL and
  generation, 2026-11-09, third of three runs. The untraced call path
  is unchanged within noise against the unit 2 report: `k-hop-3-select`
  2,273/s (was 2,041/s; runs 1 and 2: 2,041, 2,128), bound lookups
  277,762/s (was 263,144/s), `guarded-shape-repeat` 1,475/s (was
  1,256/s). The new `traced-k-hop-3-select` row runs the same query
  under `trace-prolog` to a null stream: 1,099/s (runs 1 and 2: 1,266,
  1,408), so tracing roughly halves this query's throughput when it is
  on and costs nothing when it is off.
- **Unit 4, tabling, the chain case's before** (#122):
  `results/prolog-before-u4-chain-linux-xen-1-1798080.report`, same host, SBCL
  and generation, 2026-11-10, third of three runs, taken before any
  tabling code. The new `bench-tabled-chain` case runs the ring's
  recursive `pbp-path/2` down a 200-node chain, which has no cycle, so
  the untabled recursion finishes: `chain-closure-untabled` 0.085 s,
  199 solutions (runs 1 and 2: 0.083, 0.084). The case adds a
  `chain-closure-tabled` row on an engine with `table-functor`; the
  ring row stays the termination check, this one is the per-call cost
  of a table against a plain recursion.
- **Unit 4, tabling, after** (#122):
  `results/prolog-after-u4-linux-xen-1-d5eaa6e.report`, same host, SBCL and
  generation, 2026-11-10, third of three runs, `pbp-path/2` tabled by
  the bench. `recursive-ring-closure` completes: 200 solutions in
  0.444 s (runs 1 and 2: 0.487, 0.545) where the before exhausted the
  control stack in 0.09 s with none; the right-recursive rule
  evaluates one table per node inside its caller's, which is where the
  time goes. `chain-closure-tabled` 0.108 s (0.112, 0.115) against
  `chain-closure-untabled` 0.080 s (0.097, 0.090): the tabling tax on
  an acyclic query, about a third. The spine row is deferred to unit 5
  (#122: a bare bench image cannot open the application's store
  without its schema classes).
- **Unit 5, aggregation and graph predicates, the before** (#123):
  `results/prolog-before-u5-linux-xen-1-4d2fd2c.report`, same host, SBCL and
  generation, 2026-11-10, third of three runs, engine at the unit 4
  merge. `bench-graph-predicates` gains two hand-written rows:
  `reachable-closure-handwritten`, a left-recursive tabled `pbp-lpath/2`
  closure from 100 starts over the 200-node chords ring, 130/s (runs 1
  and 2: 147, 128), and `aggregate-count-findall`, `findall` plus a
  `lisp` length over each start's two-hop neighbourhood, 50,000/s (a
  neighbourhood of one to four paths). The existing rows on this
  engine: `k-hop-3-select` 1,064/s (1,266, 1,163; the unit 3 report
  read 2,273/s on the pre-tabling engine, so the after is read against
  this run, not that one) and `shortest-path-lisp-bfs` 667/s (800,
  654). The case records `k-hop-3-predicate`, `reachable-predicate`,
  `aggregate-count-predicate` and `shortest-path-predicate` when the
  predicates exist in the image.
- **Unit 5, aggregation and graph predicates, after** (#123):
  `results/prolog-after-u5-linux-xen-1-faacd94.report`, same host, SBCL and
  generation, 2026-11-10, third of three runs, `graph-db/algorithms`
  loaded. `k-hop-3-predicate` 33,333/s (runs 1 and 2: 20,000, 25,000)
  against `k-hop-3-select` 1,064/s: distinct nodes at distance 3
  against one row per walk, so the work differs, but this is the query
  a reader writes either way. `shortest-path-predicate` 961/s (1,020,
  752) against `shortest-path-lisp-bfs` 224/s (1,064, 238; the BFS row
  is noisy on this host). `reachable-predicate` 244/s (216, 220)
  against the hand-written closure's 245/s: the same tabled shape made
  a predicate. `aggregate-count-predicate` 50,000/s (33,322, 33,333)
  against `findall` plus `lisp` at 50,000/s: a one-to-four-path
  neighbourhood either way. The spine row stays deferred (#123: the
  predicate reaches the application's image with the release).
- **Unit 6, the compiled query cache, the before** (#376):
  `results/perf-before-u6-linux-xen-1-0729954.report`, same host, SBCL and
  generation, 2026-11-10, third of three runs, engine at the unit 5
  merge, the three cases in one image through the new `run-perf-only`.
  `guarded-shape-repeat` 2,008/s (runs 1 and 2: 1,520, 1,634);
  `two-hop-related` (the consumer's guarded two-hop read from
  `bench-claim-linking`) 840/s (966, 847); the new `rules-rerun` case
  (one rule over 2,000 base claims, `run-rule` 20 times) 12.1 s for
  the 20 runs, 0.60 s per run (12.2, 12.6). Each run of a rule
  interprets its body's `select` afresh today.
- **Unit 6, the compiled query cache, after** (#376):
  `results/perf-after-u6-linux-xen-1-20f933b.report`, same host, SBCL and
  generation, 2026-11-10, third of three runs. Where the cache applies
  it is 1.5×: the new `guarded-goals-repeat` pair (goals guarded once,
  500 runs) 11,904/s compiled (runs 1 and 2: 12,499, 13,513) against
  7,936/s interpreted (8,196, 9,090). The three plan cases barely
  move, because the select is a small part of each: `guarded-shape-
  repeat` 1,873/s (2,347, 2,358) against 2,008 before, noise, since a
  guarded call is 0.55 ms of which the guard's own per-request setup
  is 0.35 ms and the select 0.08 ms compiled (the probe on #376; the
  guard's cost is #489); `two-hop-related` 935/s (905, 893) against
  840; `rules-rerun` 11.4 s for 20 runs (11.4, 11.3) against 12.1,
  the rest of a run being its sweep and writes.
- **Unit 7, the touched-at index, the before** (#392):
  `results/perf-before-u7-linux-xen-1-bc44486.report`, same host, SBCL and
  generation, 2026-11-11, third of three runs, engine at the unit 6
  merge, `bench-change-feed-cursor` alone through `run-perf-only`:
  the claim-first feed text over 20,000 claims with the cursor past
  95 % of them, 5.98 s (runs 1 and 2: 7.02, 6.16) for its 1,000 rows.
  The goal enumerates the namespace key by key and filters by instant.
- **#373, the near endpoint checked once per adjacency read, the
  before**: `results/perf-before-373-linux-xen-1-7f8149b.report`, same host,
  SBCL and generation, 2026-11-17, third of three runs,
  `bench-claim-linking` alone through `run-perf-only`:
  `two-hop-node-claims` 5128/s (4545, 5128), `two-hop-claim-endpoint`
  7142/s (4545, 7142), `two-hop-claims-touching` 3571/s (3390, 3448),
  `two-hop-related` 905/s (803, 930), `claim-sweep-backfill` 24.2 s
  (24.5, 23.4). Every emitted edge paid two endpoint lookups.
- **#373, after**: `results/perf-after-373-linux-xen-1-f4b0c1b.report`, same
  host, 2026-11-17, third of three runs: `two-hop-node-claims` 5000/s
  (5128, 4878), `two-hop-claim-endpoint` 6666/s (6451, 6896),
  `two-hop-claims-touching` 2500/s (3571, 3390), `two-hop-related`
  901/s (881, 855), `claim-sweep-backfill` 24.7 s (24.1, 23.1).
  **No measurable change**: the two-hop cases are 200 reads timed to
  the millisecond, and the lookup saved was a warm node-cache hit of
  about 200 ns since PR #377's id hash. The change stands as four
  lookups per hop instead of ten, proved by the count test in
  `tests/graph-tests.lisp`, not as a speed-up; what remains of the
  edge path's cost on this bench is not the endpoint validation.
- **Unit 7, the touched-at index, after** (#392):
  `results/perf-after-u7-linux-xen-1-b7de121.report`, same host, SBCL and
  generation, 2026-11-12, third of three runs, the same bench and
  text: 0.047 s (runs 1 and 2: 0.058, 0.046) for the same 1,000 rows,
  about 125× the before. The pair fuses into `claim-touched-after/4`,
  which reads the touched-at index from the cursor; the `claim/7` goal
  filters each row by its bound-claim route.
- **#505, a goal's continuation written once**:
  `bench-rule-first-compile` (`tests/perf/run-bench.sh`), `linux-xen-1`, SBCL
  2.6.6, 2026-12-01, third of three runs each side: the drain that
  first compiles a forward rule took 0.5 s and 36 MB for 2 goals, 2.4 s
  and 259 MB for 4 and 10.8 s and 1,575 MB for 6 before (cd33177), and
  0.47 s and 18 MB, 0.31 s and 34 MB and 0.40 s and 41 MB after
  (6a8a17a); 8 goals, which exhausted a 4 GB heap, take 0.41 s and
  49 MB. The call path at run time is unchanged within noise:
  `results/prolog-before-505-linux-xen-1-cd33177.report` against
  `results/prolog-after-505-linux-xen-1-6a8a17a.report`, normal scale, each
  from a fresh worktree: `k-hop-3-select` 1,587/s before (runs 1 and
  2: 1,099, 1,639) and 1,316/s after (1,389, 1,667),
  `guarded-goals-repeat-compiled` 5,154/s (4,425, 4,902) and 5,000/s
  (5,000, 5,747), `traced-k-hop-3-select` 1,163/s (1,124, 1,235) and
  1,042/s (893, 1,163).
- **#507, the goals after an if with an else arm compiled once**:
  `bench-if-else-tail` (`tests/perf/run-bench.sh`), `linux-xen-1`, SBCL 2.6.6,
  normal scale, 2026-12-01, third of three runs each side, the after
  from a fresh worktree. The native compile of a select with N such
  goals in a row: 4 arms 0.54 s and 60 MB, 6 arms 2.6 s and 379 MB,
  8 arms 22.4 s and 2,735 MB before (49de6cf); 0.09 s and 8 MB, 0.11 s
  and 10 MB, 0.10 s and 14 MB after (ea1aa8c). `if-else-tail-run`, the
  compiled 6-arm select run 200,000 times: 50,376/s before (runs 1 and
  2: 50,605, 48,970), 118,200/s after (180,826, 134,405); the function
  it runs is a 64th the size. The rest of the Prolog bench is unchanged
  within noise with #507 and #508 both in:
  `results/prolog-after-505-linux-xen-1-6a8a17a.report` against
  `results/prolog-after-507-linux-xen-1-ea1aa8c.report`, `k-hop-3-select`
  1,316/s (1,389, 1,667) and 1,471/s (1,724, 1,724),
  `guarded-goals-repeat-compiled` 5,000/s (5,000, 5,747) and 6,173/s
  (4,808, 5,102).
- **#509, the tuple reconcile**:
  `bench-union-forward-step` (`tests/perf/run-bench.sh`), `linux-xen-1`, SBCL
  2.6.6, 2026-12-01, third of three runs. A forward step for a rule
  whose head drops the object, so one base tuple owns N derivations,
  into a temporal family that merges them into a run or a non-temporal
  one that does not: `union-step-flat-1` 5.0 ms,
  `union-step-merging-1` 5.001 ms, `union-step-flat-10` 6.001 ms,
  `union-step-merging-10` 6.0 ms, `union-step-flat-100` 10.0 ms and
  `union-step-merging-100` 16.001 ms (runs 1 and 2, flat and merging
  at N = 1, 10 and 100: 5.0/7.0/10.0 against 5.0/6.001/16.0, and
  5.0/7.0/10.0 against 6.0/6.0/14.001). The clock reads whole
  milliseconds. Both steps grow with the tuple's derivations;
  re-deriving the whole tuple adds about 6 ms at N = 100 and nothing
  measurable at 1 and 10.
- **#509, unit 3, against closed history, the before**:
  `bench-sequenced-full-pass` and `bench-sequenced-forward-step`
  (`tests/perf/run-bench.sh`), `linux-xen-1`, SBCL 2.6.6, 2026-12-01, at
  564a72b with unit 3's passes not in yet: a full pass evaluates the
  body as written, so it reads and derives every ended deployment.
  The store holds 100 apps with one open deployment each from
  2020-01-01, plus N other apps whose one deployment ended in 2021.
  One `run-rule` from scratch and the same call again, each the
  median of five fresh stores: `seq-full-0` 380 ms and `seq-again-0`
  35 ms, `seq-full-1000` 6,413 ms and `seq-again-1000` 241 ms,
  `seq-full-10000` 160,571 ms and `seq-again-10000` 1,517 ms. With
  forward mode on, one commit closing an open deployment at
  2021-06-30 and its step, the median of five on one store:
  `seq-step-0` 6.0 ms, `seq-step-1000` 9.0 ms and `seq-step-10000`
  7.0 ms. The host ran other suites at the same time. A pass grows
  with the history; a step does not.
- **#509, unit 3, against closed history, the after**: the same two
  benches, same host and SBCL, 2026-12-01, at 0126ab1 with the unit
  in: a plain pass reads the present, so it derives the 100 open
  apps' claims and no ended one. `seq-full-0` 423 ms and
  `seq-again-0` 35 ms, `seq-full-1000` 448 ms and `seq-again-1000`
  30 ms, `seq-full-10000` 280 ms and `seq-again-10000` 16 ms;
  `seq-step-0` 6.0 ms, `seq-step-1000` 8.0 ms and `seq-step-10000`
  6.0 ms. A plain pass no longer grows with the history (161 s to
  0.28 s at N = 10,000); a step is unchanged.
- **#509, unit 4, a rule with `not` over a claim, the before**:
  `bench-blocked-full-pass` and `bench-blocked-forward-step`
  (`tests/perf/run-bench.sh`), `linux-xen-1`, SBCL 2.6.6, 2026-12-02, at
  3f1d95d with unit 4's code not in yet: the rule is unit 3's with
  `(not (claim ?m pu-claim "app" ?a "paused" nil nil))` added, which
  keeps it out of the sequenced set, so a full pass evaluates the
  body as written and a change under the `not` runs the rule in
  full. The store is unit 3's: 100 apps with one open deployment
  each, plus N other apps whose one deployment ended in 2021. One
  `run-rule` from scratch and the same call again, each the median
  of five fresh stores: `not-full-0` 338 ms and `not-again-0` 24 ms,
  `not-full-1000` 5,945 ms and `not-again-1000` 259 ms,
  `not-full-10000` 154,194 ms and `not-again-10000` 2,193 ms. With
  forward mode on, one commit that writes a `paused` claim for one
  open app over March 2020 and its step, the median of five on one
  store: `not-step-0` 18.0 ms, `not-step-1000` 292 ms and
  `not-step-10000` 2,668 ms. The host ran a test suite at the same
  time. Both the pass and the step grow with the history.
- **#509, unit 4, a rule with `not` over a claim, the after**: the
  same two benches, same host and SBCL, 2026-12-02, at 3f2900a with
  the unit in: the rule is sequenced, so a plain pass reads the
  present and the `paused` claim selects the one tuple it can block.
  `not-full-0` 385 ms and `not-again-0` 45 ms, `not-full-1000`
  422 ms and `not-again-1000` 30 ms, `not-full-10000` 287 ms and
  `not-again-10000` 19 ms; `not-step-0` 7.0 ms, `not-step-1000`
  9.0 ms and `not-step-10000` 7.0 ms. The host ran another
  measurement at the same time. Neither the pass nor the step grows
  with the history any more: 154 s to 0.29 s for the pass and 2.7 s
  to 7 ms for the step at N = 10,000.
- **The 5.2.0 gate's check, 2026-12-03** (#533):
  `results/gate-5.2-linux-xen-1-dc9f970.report`, `linux-xen-1`, SBCL
  2.6.6, normal scale, against `baseline-linux-xen-1-g5.report`.
  `check-perf` failed 12 rows: `commit-per-op-Ntxn` 1,516/s against
  1,965, `commit-multigraph-n1` 665 us against 480 and `-n2` 770
  against 531, `clock-commit-local` 672 us against 544 and `-clocked`
  680 against 509, `watermark-raw-write-warm` 13,726/s against 16,597,
  `memory-open-rebuild` 1.73 s against 1.00, `memory-checkpoint`
  0.24 s against 0.18, `memory-open-image-restore` 0.51 s against
  0.40, `compact-trust-tags` 1.31 s against 1.10, `vector-knn-k10`
  140/s against 168 and `-20k` 33/s against 43. The machine was not
  quiet: a test suite ran on it and wrote to the same disk. **None of
  the 12 is 5.2's**: 5.1.0 (d466ba3) and the branch, run alternately
  twice each on the same machine in the same hour, agree on every one
  (`results/gate-5.2-ab-5.1.0-linux-xen-1-d466ba3.report` against
  `results/gate-5.2-ab-5.2-linux-xen-1-dc9f970.report`; the 5.1.0 runs
  1 and 2, then the branch's three): `commit-per-op-Ntxn` 1,431 and
  1,078 against 1,457, 1,336 and 1,516; `commit-multigraph-n1` 738
  and 803 against 676, 831 and 665; `memory-open-rebuild` 1.49 and
  1.15 against 1.45, 1.33 and 1.73; `vector-knn-k10` 138 and 143
  against 149, 133 and 140. `clause-assert` and `clock-commit-local`,
  which differed in the whole runs, agree when run alone three times
  an image, twice a side (494 to 609/s against 529 to 611; 676 to
  716 us against 675 to 865). `reopen` is faster on the branch: 3.8
  to 4.1 s against 5.8 and 6.0. The distance to the baseline is
  placed by the next entry. The baseline also lacks 38 labels added
  since. The 5.1.0 tree needed the fix below to run at all.
- **The same check on a quiet machine, 2026-12-04** (#533, #537):
  `results/gate-5.2-quiet-linux-xen-1-5ca563f.report`, load 0.85 at
  the start. `check-perf` failed 16 rows, so the day before's failure
  was not load. The same benches at the commit the g5 baseline was
  blessed from, the same hour
  (`results/baseline-commit-today-linux-xen-1-3970454.report`), sort
  the rows:
  - *The commit path, eight rows, is a change in the code* (#537).
    The baseline's commit still meets the baseline; the branch does
    not: `commit-per-op-Ntxn` 1,812/s at the baseline's commit and
    1,561 on the branch, `commit-multigraph-n1` 529 us and 705,
    `clock-commit-local` 530 us and 706. Runs at v4.0.0, v4.1.0 and
    three commits of early November put the whole step at #422, the
    transaction id written into the `.txn` file's header after the
    commit lock: `results/commit-before-422-linux-xen-1-abb2704.report`
    against `results/commit-after-422-linux-xen-1-ef57973.report`,
    1,733/s to 1,520, 562 us to 700, 565 us to 678. The patch opens
    the file again through a stream: about 120 us a commit. 5.0.0 and
    5.1.0 shipped with it; "#537" below is the fix.
  - *Six rows are the machine:* the baseline's own commit misses them
    today too (`vector-knn-k10` 132/s against 168 and `-20k` 37
    against 43, `memory-checkpoint` 0.23 s against 0.18,
    `memory-open-image-restore` 0.50 s against 0.40,
    `compact-trust-tags` 1.26 s against 1.10,
    `clock-epoch-alloc-contended`). They want a re-bless.
  - `memory-open-rebuild` (1.16 s at the baseline's commit, 1.42 on
    the branch) and `watermark-persist-warm` are not placed.
  Single runs: differences under about a tenth are noise.
- **5.2.0 was cut without a passing check,** on Kevin's word,
  2026-12-04 (#533). The eight commit rows were fixed on the release
  branch ("#537" below) and measured against the released code, not
  against the baseline: the machine was busy on the day. The six
  rows the machine has drifted on, the two not placed and the 38
  labels with no baseline go to a re-bless after the release (#540).
- **5.2.1 was cut before its check,** on Kevin's word, 2026-12-06
  (#544): one fix, to the linear hash's split and removal (#543),
  out as soon as it could be. Measured instead, by turns against
  5.2.0's code, 200,000 inserts, 200,000 reads and 20,000 removals
  of one table: inserts and reads inside the runs' spread, a removal
  about 6% slower.
  - **The check, after the release:** the whole suite at normal
    scale, 5.2.0 (90e4b27) and 5.2.1 (8e4d143) by turns, four rounds
    on `linux-xeon-1`, SBCL 2.6.6, 2026-12-06, each 5.2.1 report
    checked against the 5.2.0 report of its round. Not against the
    blessed baseline: that is `linux-xen-1`'s, which was busy all
    day, and #540 is open on it.
  - Three rounds were quiet (load 1 to 3 but for one run's first
    minute) and one was not (another
    program took 8 to 14 cores during both of its runs; 30 rows
    failed, across every area). Over the quiet three, taking each
    release's best: of 78 rows timed above five milliseconds, the
    median moved 0.8% in 5.2.1's favour, the worst 14.3% against
    it, and none passed the 15% tolerance. No row failed in all
    three. `insert-vertices`, `insert-edges` and `delete-vertices`
    are within 2%.
  - Seven rows are timed at one to four milliseconds, and the
    clock steps by one. Six of them failed or doubled in one round
    or another: `scan-committed`, `clock-attach`, `k-hop-3-select`,
    `k-hop-3-predicate`, `aggregate-count-predicate` and
    `aggregate-count-findall`. `aggregate-count-predicate` read 2 ms for
    5.2.1 in all three quiet rounds and 1 ms for 5.2.0 in two; its
    case run alone six times a side read 1 or 2 ms on both, four
    and two for 5.2.0, three and three for 5.2.1. The clock, not
    the code.
  - The quietest round is kept:
    `results/gate-5.2.1-ab-5.2.0-linux-xeon-1-90e4b27.report` and
    `results/gate-5.2.1-ab-5.2.1-linux-xeon-1-8e4d143.report`.
- **5.3.0's check, after the release** (#597): the whole suite at
  normal scale, 5.2.1 (8e4d143) and 5.3.0 (839d5f0) by turns, four
  rounds on `linux-xeon-1`, SBCL 2.6.6, 2026-12-10, each 5.3.0 report
  checked against the 5.2.1 report of its round, on Kevin's word: the
  baseline machine, `linux-xen-1`, was busy with other tests all day.
  - Three rounds were quiet, at loads of 1.3 to 2.6. In the fourth,
    5.2.1's run started at 8.8, and that round is set aside.
  - Over the quiet three, taking each release's best: of 78 rows timed
    above five milliseconds, the median moved 0.8% against 5.3.0 and
    the worst 14.3% (`key-page-last-500`, 42 to 48 ms). None passed
    the 15% tolerance, and no row failed in all three rounds.
    `insert-vertices`, `insert-edges` and `delete-vertices` are within
    2%.
  - One row leaned the same way in every round: `key-page-first-500`,
    49, 49 and 51 ms on 5.2.1 against 58, 54 and 59 ms on 5.3.0, about
    10% on the best of each. It is not explained here; the one key
    order of #571 and #576 is a guess, not a measurement.
  - The seven rows under five milliseconds flapped as before, the
    clock stepping by one.
  - The quietest round is kept:
    `results/gate-5.3.0-ab-5.2.1-linux-xeon-1-8e4d143.report` and
    `results/gate-5.3.0-ab-5.3.0-linux-xeon-1-839d5f0.report`.
- **#537, the transaction id written at the commit point.** The
  commit benches alone (`bench-commit-overhead`,
  `bench-multigraph-commit`, `bench-system-clock`), normal scale,
  `linux-xen-1`, SBCL 2.6.6, 2026-12-04. The machine was busy (load 5
  to 9), so three trees were run in turn in one window, six runs each,
  and only the columns compare. Medians: the released code (fdb108c,
  the id patched through a stream after the lock), no id written at
  all (the floor), and the fix (a81e3fb):

  | bench | stream patch | no id | id at the commit point |
  |---|---|---|---|
  | commit-per-op-Ntxn, ops/s | 1,360 | 1,554 | 1,644 |
  | commit-multigraph-n1, us | 776 | 605 | 608 |
  | commit-multigraph-n2, us | 773 | 705 | 626 |
  | commit-multigraph-n4, us | 843 | 726 | 671 |
  | commit-multigraph-n8, us | 882 | 759 | 686 |
  | commit-multigraph-n8-rawwm, us | 834 | 787 | 703 |
  | clock-commit-local, us | 756 | 650 | 604 |
  | clock-commit-clocked, us | 774 | 669 | 628 |

  The fix beats the floor because the prepare no longer opens a
  stream either. It puts one more call under the commit lock, which
  `docs/concurrency-scaling-investigation.md` found to be what a
  commit convoy on CCL and ECL is made of, so commits on one graph
  from 1, 16 and 64 threads were measured too: 6,400 commits a cell,
  the two trees in turn, six cells a side, commits a second, medians:

  | | threads | stream patch | id at the commit point |
  |---|---|---|---|
  | CCL 1.13 | 1 | 366 | 667 |
  | | 16 | 386 | 402 |
  | | 64 | 242 | 243 |
  | ECL 26.5.5 | 1 | 325 | 365 |
  | | 16 | 217 | 216 |
  | | 64 | 188 | 195 |
  | SBCL 2.6.6 | 1 | 1,622 | 2,012 |
  | | 16 | 1,070 | 1,021 |
  | | 64 | 957 | 1,070 |

  No cell is slower beyond its spread (SBCL at 16 threads: 934 to
  1,083 against 865 to 1,104), and no commit failed.
- **#538, the count rebuild** (`bench-count-rebuild`, not in
  `run-perf`; `tests/perf/run-bench.sh bench-count-rebuild`). It
  times `rebuild-count-indexes` over a claim family of 20,000 binary
  claims with distinct keys at small scale: three declarations on two
  owners, one a subclass of the other. `linux-xen-1`, SBCL 2.6.6,
  2026-12-04, three runs a side: 5.79, 5.71 and 5.81 s before
  (07e4128), 1.95, 1.95 and 2.07 s after (66e8566). On a store of
  about 940,000 claims, 24 declarations and 1,876,439 count entries:
  1,208 s before (#521's measurement), 301 s after, every entry equal
  to the one the store held. What remains is reading the nodes, about
  100 us each (#539).
- **`rules-rerun` could not run from 2026-11-10 to 2026-12-03.** Its
  rule's head and body were plain strings broken with a tilde, read
  as an eighth argument, so the rule was refused and `run-perf`
  stopped there with no report; no release ritual had run it whole
  since. Fixed at dc9f970: 20 runs in 9.4 s.

- **The replication and view fixes of 7 to 9 December, measured after
  them** (`run-replication-bench`, GH #574). The benches were written
  after the fixes, so the "before" is `f76d66a` with the bench file
  added. Both sides at normal scale by turns, three rounds, `linux-xen-1`,
  SBCL 2.6.6, 2026-12-09, from fresh worktrees, with `bench-view`,
  `bench-peer-replication` and `bench-vector-search` alongside. The
  machine had a load of 6 to 10 of 30 cores from other work, and in
  rounds 2 and 3 a test run of this session's. Medians of three, per
  second:

  | cell | before | after | |
  |---|---:|---:|---:|
  | `slave-catchup`, `slave-live` | 296, 469 | 309, 471 | within spread |
  | `peer-sync-first`, `-idle`, `-changed`, `-purge` | 376, 4.8, 1,640, 338 | 388, 4.7, 1,555, 356 | within spread |
  | `peer-push-edit`, `-conflict`, `-new` | 733, 632, 561 | 715, 692, 541 | within spread |
  | `view-walk-full` (entries) | 97,924 | 107,435 | 1.10 |
  | `view-walk-range-1pct` | 623 | 802 | 1.29 |
  | `view-walk-exit-10` | 37,945 | 27.1 | 0.0007 |
  | `view-walk-count-10` | 38,708 | 39,340 | 1.02 |
  | `view-commit-1-while-walking` | 1 in 30 s | 315 | |

  The rest, the existing benches' included, are within the runs'
  spread. Leaving a walk early without `:count` now reads its whole
  range first (#568): a walk of 50,000 entries that stops at ten takes
  37 ms where it took 26 µs, and with `:count 10` it costs what it did.
  Before #568 the walker held the view's lock to its end, and a commit's
  view update, which does not wait in the lock's queue (#575), got in
  once in 30 s. An idle sync, with 4,501 vertices and 4,500 edges in scope, takes 0.2 s on
  both. With hub and device editing different fields of the same 450
  nodes and no merge policy, the hub kept both edits of 0 before and of
  all 450 after (#566). Round 1, the one with no other run of this
  session's, is kept: `results/replication-574-before-linux-xen-1-f76d66a.report`
  and `results/replication-574-after-linux-xen-1-3cece49.report`.
- **#630, a relationship between two nodes stored each way, the
  before** (`bench-claim-edges`, through `run-perf-only`):
  `results/claim-edges-630-before-linux-xen-1-5a3d33a.report`, SBCL,
  generation 5, 2026-12-15, the third of three runs by turns in a
  fresh image each, on a clean build, with the machine at a load of 3
  to 4 on 30 cores from other work. 1,000 nodes, 6,000 relationships,
  200 read keys read 20 times. Two ways, the ones the engine has
  before #630: **keys**, binary vertex claims whose ends are keys
  only, and **linked**, the same with `subject-of` and `object-of`.
  Runs 1 and 2 in brackets.

  | Case | keys | linked |
  |---|---|---|
  | writes per second | 782 (601, 748) | 259 (274, 268) |
  | bytes per relationship, heap and indexes | 1,445 | 1,763 |
  | one hop per second | 10,638 (9,324, 10,638) | 6,546 (6,006, 6,896) |
  | three hops per second | 1,601 (1,306, 1,511) | 906 (918, 927) |
  | a hop of any relation per second | 7,812 (5,780, 8,032) | 4,678 (5,102, 5,277) |
  | `claim/7` by subject per second | 1,590 (1,294, 1,580) | 1,717 (1,636, 1,743) |
  | `claim/7` by object per second | 1,726 (1,128, 1,649) | 1,539 (1,498, 1,608) |
  | a rule's first run, 2,000 derived | 20.2 s (16.0, 19.9) | 15.4 s (15.1, 15.7) |
  | one forward step | 10.2 ms (7.4, 7.7) | 7.6 ms (7.8, 8.2) |
  | a claim's premises per second | 3,174 (2,998, 3,356) | 3,110 (3,132, 3,037) |
  | what rests on a claim per second | 3,208 (3,750, 2,964) | 3,490 (3,475, 3,202) |
  | a retract and a re-assert per second | 162 (144, 157) | 179 (167, 155) |

  Each way gave the same answers: 400 ends at one hop, 1,600 paths at
  three, 1,200 ends of any relation. A hop answers "the other ends
  that hold now": current, a presence, valid at the instant. The
  linked way writes at a third of the keys way's rate and reads a hop
  slower: it pays two more nodes per relationship and walks through
  the claim. The last two rows are the "before" for #632, a citation
  read by key string.
- **#630, the after: the same relationship as a link claim, an edge**
  (`bench-claim-edges` with its third way, at 518b81b):
  `results/claim-edges-630-after-linux-xen-1-518b81b.report`, same
  host, SBCL and generation, 2026-12-15, the third of three runs in a
  fresh image each on a clean build, the machine at a load of about 3
  on 30 cores. Runs 1 and 2 in brackets. **edges**: a family with
  `:links t`, each relation an edge class, written by `make-claim`.

  | Case | keys | linked | edges |
  |---|---|---|---|
  | writes per second | 716 (579, 773) | 283 (274, 273) | 416 (411, 427) |
  | bytes per relationship | 1,445 | 1,763 | 1,563 |
  | one hop from a key, per second | 12,345 (8,676, 11,080) | 4,975 (5,063, 5,383) | 8,772 (10,126, 7,874) |
  | three hops from a key, per second | 1,589 (1,305, 1,544) | 768 (756, 761) | 1,458 (1,333, 1,328) |
  | a hop of any relation, per second | 7,952 (6,125, 8,048) | 4,028 (4,193, 4,057) | 4,094 (4,499, 4,381) |
  | `claim/7` by subject per second | 1,446 (865, 1,486) | 1,474 (1,356, 1,483) | 1,510 (1,343, 1,420) |
  | `claim/7` by object per second | 1,433 (1,275, 1,354) | 1,369 (1,310, 1,397) | 1,205 (1,184, 1,289) |
  | a rule's first run, 2,000 derived | 19.9 s (15.4, 20.6) | 15.6 s (14.6, 14.8) | 8.0 s (8.3, 8.6) |
  | one forward step | 7.1 ms (7.2, 8.8) | 7.7 ms (8.4, 12.3) | 6.6 ms (6.7, 12.2) |
  | a claim's premises per second | 3,082 (2,841, 2,896) | 2,787 (2,825, 2,708) | 2,859 (2,915, 2,753) |
  | what rests on a claim per second | 3,248 (3,164, 3,195) | 3,107 (3,046, 3,313) | 2,821 (3,118, 3,204) |
  | a retract and a re-assert per second | 162 (176, 171) | 167 (166, 125) | 159 (162, 169) |

  Each way gave the same answers. Read with the before above, taken
  the same night on the same build chain:
  - **The keys way did not move** beyond the runs' spread.
  - **The linked way's hop is slower than before**: 4,975 a second
    where it was 6,546 (6,006, 6,896), and three hops 768 where they
    were 906. `node-claims` with no `:family` now also asks the node
    for its link claims, one adjacency probe per link class in the
    image, five here. With `:family` naming a family without links it
    asks nothing more.
  - **Edges beat the linked way on every case but two** that are
    within the spread (`claim/7` by object, what rests on a claim),
    and a rule's first run takes half the time: a derived link is one
    node, where a derived vertex claim is linked with two more.
  - **Against the keys way, edges write at 58% of its rate, take 8%
    more bytes, and hop from a key slower.** A hop here starts from a
    key and returns keys, so that the three ways answer alike; for the
    edge way that is an index lookup of the start node and a slot read
    of each end, on top of the walk. The slower cases are #633.
- **#630, an edge hop taken apart** (`bench-claim-edge-walks`, at
  9b01d48): `results/claim-edges-630-walks-linux-xen-1-9b01d48.report`,
  same host and night, the third of three runs. The same store as the
  edges way; 200 start nodes in hand, read 20 times.

  | Case | one hop per second | three hops per second |
  |---|---|---|
  | as a walk is: each edge's claim tested, the clock read per edge | 17,315 (16,460, 15,094) | 2,188 (2,192, 2,163) |
  | the instant bound once (`*claim-walk-instant*`) | 39,602 (22,471, 37,382) | 5,181 (4,329, 5,000) |
  | past the test: the adjacency read alone | 86,955 (85,105, 86,955) | 11,461 (5,391, 10,723) |

  From a node in hand, a walk along link edges is faster than the keys
  way's lookup by key (12,345 and 1,589 above) as it stands, about
  three times faster with the instant bound, and seven times faster as
  bare adjacency. The walk's test is most of a hop's cost: reading the
  clock for each edge, then reading the edge's claim slots and
  comparing its extent. A rule run now binds the instant once
  (`*claim-walk-instant*`), so a rule's walk is the second row; a
  caller's own walk is the first until #633.
- **#634, a thing found by a value a neighbouring claim holds**
  (`bench-value-across-an-edge`, at 288dfbb):
  `results/claim-edges-630-value-linux-xen-1-288dfbb.report`,
  `linux-xen-1`, SBCL 2.6.6, 2026-12-15, the third of three runs.
  5,000 things, each with one name claim (a binary vertex claim whose
  object is a value); 1,000 names read 20 times a case.

  | Case | per second |
  |---|---|
  | the claim by its value, its subject's key the answer | 19,821 (19,626, 21,691) |
  | the claim by its value, then its `subject-of` edge to the thing | 15,747 (15,408, 17,391) |
  | the claim by its value, then the thing by the key the claim names | 12,165 (12,570, 12,763) |
  | the edge alone, from a claim in hand | 85,468 (103,089, 104,163) |
  | yardstick: the value as an indexed slot of the thing | 27,247 (25,125, 24,067) |

  Writing the name claims: 385 a second with the edge (372, 373) and
  761 key only (731, 796); 1,754 and 1,594 bytes a claim. The two-step
  lookup runs at about 63% of the yardstick, and the edge is the small
  part of it: most of the time is the claim lookup by value. What to
  do about it, if anything, is #634.
- **#632, a claim about a claim, three ways** (`bench-edge-ends`, at
  e837de5): `results/edge-ends-632-linux-xen-1-e837de5.report`,
  `linux-xen-1`, SBCL 2.6.6, generation 5, 2026-12-16, the third of
  three rounds, each in a fresh image on a clean build, the machine at
  a load of 2 to 4 on 30 cores. Rounds 1 and 2 in brackets. The three
  ways run one after another on fresh stores of the same data, in an
  order that rotates by round, so each is first, second and last
  once. 20,000 link claims between things; the first 10,000 each cite
  two of the second 10,000: 20,000 citations, 500 to a transaction.
  500 citing and 500 cited claims are read 40 times a case, and every
  case returns the same 1,000 claims. **key record**: the rules
  layer's `derivation` record as `run-rule` writes it, read by
  `premises-of` and `dependents-of`. **link claim**: a link claim
  from the citing claim to the cited, both nodes given. **bare
  edge**: a slotless edge between the same two.

  Ten claims out of each thing (2,000 things), so a key's index read
  returns ten claims and renders ten identity keys to find its one:

  | Case | key record | link claim | bare edge |
  |---|---|---|---|
  | citations written per second | 637 (621, 646) | 566 (561, 574) | 2,841 (2,304, 2,878) |
  | bytes per citation, the two allocator regions | 1,777 | 1,869 | 160 |
  | a claim's premises per second, through the liveness test | n/a | 42,461 (39,999, 42,642) | 40,402 (33,726, 41,492) |
  | a claim's premises per second, past it | 1,269 (1,162, 1,232) | 61,917 (52,768, 35,586) | 66,004 (50,249, 70,919) |
  | what rests on a claim per second, past it | 1,284 (1,294, 1,264) | 69,442 (70,420, 53,617) | 68,025 (49,138, 66,664) |
  | premises, the key resolved in a known family | 2,558 (2,482, 2,413) | | |

  One claim out of each thing (20,000 things), the key record's best
  case:

  | Case | key record | link claim | bare edge |
  |---|---|---|---|
  | citations written per second | 663 (616, 653) | 595 (599, 604) | 2,616 (2,651, 2,638) |
  | bytes per citation, the two allocator regions | 1,791 | 1,895 | 160 |
  | a claim's premises per second, through the liveness test | n/a | 37,452 (37,949, 35,970) | 36,696 (35,272, 34,304) |
  | a claim's premises per second, past it | 1,610 (1,409, 1,708) | 70,669 (58,822, 51,946) | 62,303 (54,346, 55,246) |
  | what rests on a claim per second, past it | 1,816 (1,868, 1,831) | 58,477 (70,420, 64,722) | 64,306 (49,503, 41,579) |
  | premises, the key resolved in a known family | 5,045 (5,177, 5,535) | | |

  What the cases are. "Past it" reads each edge whether or not it is
  live and skips a deleted one, as a reader of history does, and
  looks the far end up; `premises-of` applies no liveness test
  either. "Through the liveness test" is `map-edges` as a walk calls
  it: for an edge that ends at an edge that is a missed probe of the
  vertex table, the edge, and its two ends. "In a known family" is
  one index read a record in place of `premises-of`'s one a
  registered family (twelve in the bench's image).

  Reading is where the forms differ. A claim's premises by an edge,
  through the liveness test, are 23 to 34 times faster than
  `premises-of` and 7 to 17 times faster than a key resolved in a
  known family, the smaller figure where a key's index read returns
  one claim. Writing a link claim is slower than the key record in
  every round of both shapes, by 3% to 11% and about a tenth in five
  rounds of six. It takes 5%
  to 6% more of the allocator regions, and one row of the edge table
  with two adjacency entries and a pair entry where the key record
  takes one row of the vertex table; the store's files did not grow
  at this size, so the rows are not in the figure. The bare edge is
  the floor: the claim's slots, its two identity keys and its indexes
  are over nine tenths of a citation's bytes and about four fifths of
  its write time, in either form.
- **#646, a derived claim and its rule** (`bench-rule-edge`, at
  0b35d47): `results/rule-edge-646-linux-xen-1-0b35d47.report`,
  `linux-xen-1`, SBCL 2.6.6, generation 5, 2026-12-16, the third of
  three rounds, each in a fresh image. Rounds 1 and 2 in brackets.
  Another session's jobs held the load between 11 and 18 on 30 cores
  through rounds 1 and 2; it fell to 4 by the end of round 3. The
  ways run one after
  another on fresh stores of the same data, in an order that rotates
  by round, so each is first, second and last once. 1,000 things and
  10,000 derived claims, 250 to a transaction, each with producer
  `rule/NAME`, a rule version and standing inferred; the rules are
  stored `rule` records, made first. **name**: the producer alone, as
  today. **given**: plus a slotless edge from the claim to its rule's
  record, the record in hand, as `run-rule` would hold it.
  **found**: the same edge, the record found by `find-rule` on the
  producer's name at each write. A vertex claim is a binary claim
  whose object is a value, with its `subject-of` edge to its thing; a
  link claim is the edge between two things, so the rule's edge
  starts at an edge. One rule concluded all 10,000 claims, or 100
  rules 100 each.

  | Claims written per second | name | given | found |
  |---|---|---|---|
  | vertex claim, one rule | 418 (435, 391) | 381 (323, 376) | 352 (305, 298) |
  | vertex claim, 100 rules | 448 (383, 396) | 390 (331, 351) | 352 (313, 307) |
  | link claim, one rule | 499 (425, 425) | 426 (367, 343) | 379 (320, 315) |
  | link claim, 100 rules | 500 (444, 425) | 409 (341, 354) | 393 (331, 327) |

  Bytes per claim, the two allocator regions: 1,554 and 1,434 by
  name, 1,714 and 1,594 with the edge, vertex and link claim: 160
  more, about a tenth. The store's files did not grow at this size.

  1,000 claims, read 40 times a case, and every rule's claims, read
  enough times to make 40,000; every way finds one rule for each of
  the 1,000 claims, and the same 10,000 claims. A claim's rule by name parses the producer and
  calls `find-rule`; by the edge it is `map-edges` out of the claim
  and the far end. A rule's claims by name is `claims-by-producer`
  over the family; by the edge, `map-edges` into the rule and each
  far end.

  | Read, per second | name | given | found |
  |---|---|---|---|
  | a claim's rule, vertex claim, one rule | 22,086 (29,939, 31,371) | 90,906 (85,650, 79,049) | 90,700 (72,990, 92,804) |
  | a claim's rule, vertex claim, 100 rules | 29,739 (22,484, 25,380) | 98,277 (91,321, 94,115) | 87,909 (91,113, 72,069) |
  | a claim's rule, link claim, one rule | 40,403 (27,173, 30,417) | 67,909 (59,789, 63,895) | 70,173 (66,776, 53,474) |
  | a claim's rule, link claim, 100 rules | 32,572 (29,805, 27,642) | 76,333 (57,387, 54,568) | 75,469 (45,505, 53,048) |
  | a rule's claims (claims), vertex claim, one rule | 204,074 (176,985, 153,841) | 215,046 (173,154, 187,786) | 186,040 (188,674, 177,772) |
  | a rule's claims (claims), vertex claim, 100 rules | 197,038 (145,449, 130,288) | 180,989 (143,364, 172,408) | 205,121 (178,566, 188,673) |
  | a rule's claims (claims), link claim, one rule | 141,839 (102,298, 111,416) | 110,189 (91,321, 66,999) | 99,006 (100,247, 78,429) |
  | a rule's claims (claims), link claim, 100 rules | 115,603 (93,893, 91,951) | 112,990 (86,204, 103,090) | 110,189 (79,678, 94,559) |

  Over the twelve runs of each way, the edge with the rule in hand
  writes at 0.86 of the rate by name (0.74 to 0.96), about 0.4 ms a
  claim, near the 0.35 ms a bare edge takes alone (#632); found at
  each write, 0.77 (0.70 to 0.84), about 0.7 ms. One rule holding
  10,000 incoming edges writes no slower than a hundred holding 100.
  A claim's rule is 1.7 to 4.1 times faster by the edge, 2.4 in the
  middle. A rule's claims are no faster (0.60 to 1.32 of the rate by
  name, 0.98 in the middle): the producer index is already one read
  of exactly those claims. The derived claims are written with
  `make-claim`, not by a rule run, which also evaluates the body and
  writes a derivation record a premise, so in a run the edge is a
  smaller share than here.
- **#646, built: the engine's producer edge** (`bench-rule-edge`, at
  9e6d248 with the bench of 292a742):
  `results/rule-edge-646-built-linux-xen-1-9e6d248.report`,
  `linux-xen-1`, SBCL 2.6.6, generation 5, 2026-12-16, the third of
  three rounds in fresh images, rounds 1 and 2 in brackets, the ways
  rotated. The load rose to 23 on 30 cores in round 1 and fell to 5
  in round 3. The same data as the #646 entry above. **name**: the
  family declared `:producer-links nil`, no edge. **given**: the
  engine writes the edge, the record passed as `:producer-node`, as a
  rule run passes it. **found**: the engine finds the record by the
  producer's name. 160 bytes more a claim either way (1,554 and 1,434
  by name, 1,714 and 1,594 with the edge).

  | Claims written per second | name | given | found |
  |---|---|---|---|
  | vertex claim, one rule | 436 (495, 325) | 331 (377, 299) | 398 (348, 248) |
  | vertex claim, 100 rules | 377 (447, 315) | 331 (294, 282) | 327 (260, 250) |
  | link claim, one rule | 478 (361, 351) | 393 (292, 282) | 346 (271, 268) |
  | link claim, 100 rules | 475 (357, 493) | 408 (291, 384) | 366 (275, 351) |

  | Read, per second | name | edge (given) | edge (found) |
  |---|---|---|---|
  | a claim's rule, vertex claim, one rule | 35,873 (38,203, 26,298) | 102,037 (92,163, 57,885) | 122,694 (95,690, 71,172) |
  | a claim's rule, vertex claim, 100 rules | 30,302 (31,569, 20,460) | 100,499 (69,442, 75,612) | 103,355 (65,144, 65,251) |
  | a claim's rule, link claim, one rule | 36,100 (26,075, 24,984) | 70,919 (55,247, 44,492) | 67,909 (52,630, 48,249) |
  | a claim's rule, link claim, 100 rules | 33,221 (21,715, 32,652) | 71,299 (46,892, 61,253) | 72,070 (49,811, 73,527) |
  | a rule's claims, claims, vertex claim, one rule | 198,014 (211,632, 140,345) | 180,173 (198,999, 140,346) | 163,259 (185,179, 148,142) |
  | a rule's claims, claims, vertex claim, 100 rules | 187,788 (180,174, 129,445) | 203,038 (130,715, 139,855) | 173,906 (141,337, 127,384) |
  | a rule's claims, claims, link claim, one rule | 139,855 (113,632, 109,585) | 109,886 (70,173, 70,794) | 94,559 (66,999, 75,755) |
  | a rule's claims, claims, link claim, 100 rules | 144,923 (97,084, 125,388) | 110,800 (70,544, 101,262) | 98,519 (79,520, 110,799) |

  One `run-rule` of a stored rule over 2,000 premises, its family
  linked and opted out by turns: 146 derived claims a second linked
  (99, 138) and 151 opted out (120, 190), so 0.73 to 0.97 of the
  rate without the edge in a run, which also evaluates the body and
  writes a derivation record a premise.

  Over the twelve runs of each way, given writes at 0.81 of name
  (0.66 to 0.92), about 0.6 ms a claim; found at 0.76 (0.58 to
  0.91), about 0.8 ms. A claim's rule is 2.2 times faster by the edge
  (1.8 to 3.7); a rule's claims are no faster (0.80, 0.62 to 1.08).

  **The gate the spec set (11) was missed in two of 24 checks**:
  given at or above 0.74 of name in every run, found at or above
  0.70. Given fell to 0.66 and found to 0.58 in round 1's
  vertex-claim, 100-rule case, which ran as the load rose to 23;
  rerun alone three times at a load of 5, that case's round 1 gave
  0.73 and 0.69 and rounds 2 and 3 passed (0.95, 0.84; 0.76, 0.91). The gate compared the built engine with figures from
  another session. What it stood for, the engine's edge costing no
  more than the hand-written one, was then measured directly: a
  fourth way, **hand**, writes the same edge by hand on the opted-out
  family, as the bench at 0b35d47 did, by turns with the others in
  one image (`results/rule-edge-646-hand-linux-xen-1-ef34f04.report`,
  three rounds at a load of 4 to 5):

  | Claims written per second | name | hand | given | found | given / hand |
  |---|---|---|---|---|---|
  | vertex claim, 100 rules | 452 (519, 445) | 394 (372, 378) | 365 (384, 413) | 401 (333, 331) | 0.93 (1.03, 1.09) |
  | link claim, one rule | 476 (480, 487) | 391 (395, 380) | 380 (393, 387) | 379 (357, 350) | 0.97 (0.99, 1.02) |

  The engine's given way writes at 0.93 to 1.09 of the hand-written
  edge, 1.0 in the middle: the claim layer adds nothing measurable.
  The first case an image runs is the fastest (name at 519, 505 and
  495 a second where it ran first, 445 to 452 elsewhere at the same
  load); in round 1 that is name, which lowers that round's ratios,
  and the rotation spreads it across the ways.

- **#636: the store's migration, the claim move** (`bench-store-migration`,
  at 246812f): `linux-xen-1`, SBCL 2.6.6, 2026-12-17, three rounds of 20,000
  claims between 2,000 things in one image, the one- and three-version
  cases by turns, each on a fresh store, then one round of 5,000 for the
  slope. Other sessions held the load between 25 and 28 on 30 cores
  throughout. Each claim a binary vertex claim of a link relation,
  written in the old form; the move is `move-link-claims` to the end,
  batches of 500.

  | Claims moved a second | 20,000 claims | 5,000 claims |
  |---|---|---|
  | one version each | 121, 124, 125 | 154 |
  | three versions each | 52, 52, 52 | 55 |

  Close to linear: four times the claims, a fifth slower a claim with
  one version, the same with three. At the 20,000 rate, 100,000 claims
  with one version take about 14 minutes and with three about 32: the
  pause at one restart, per 100,000. A move writes its link with every
  slot, deletes the vertex and its own edges, and writes each later
  version in a commit of its own, so versions dominate. The first build
  rescanned the store for each batch and moved 55 a second with one
  version (review I6). Not yet measured on a real store: the first one
  to move holds its things as keys, with no nodes, until its
  application's port makes them.

- **#649, things a rule makes** (at 5a9bceb, against its base abaedd6):
  `linux-xen-1`, SBCL 2.6.6, 2026-12-23, medians of five rounds, the
  four cases side by side in four images. Other sessions held the load
  near 42 on 30 cores, so these are processor times, not wall times.
  One rule, one unary conclusion for each of 400 facts, every thing's
  node in the store beforehand except in the last row; then 40 more
  facts, one to a commit, with forward rules on.

  | | First full run | Run again | Forward step |
  |---|---|---|---|
  | a plain head, before | 7,360 ms | 501 ms | 14.0 ms |
  | a plain head, after | 7,089 ms | 508 ms | 13.4 ms |
  | `thing-key`, the things there | 7,132 ms | 543 ms | 12.4 ms |
  | `thing-key`, the things made | 8,684 ms | 536 ms | 13.6 ms |

  A rule that makes nothing costs what it did, and a node made adds
  about 4 ms to the 18 ms a conclusion takes. Those 18 ms are #658: a
  run is quadratic in what its transaction writes (12 s of wall time for
  500 conclusions, 38 s for 1,000, before and after alike).
  `bench-rule-made-things` measures the two `thing-key` cases in wall
  time.

- **#658, a transaction's cost against its size** (at c767561, against
  its base 5cff117): `linux-xen-1`, SBCL 2.6.6, 2026-12-23, both sides
  at once in images of their own, processor time in ms. Other sessions
  held the load near 35 on 30 cores. Two rounds to 500, one above.

  | A rule's first run | Conclusions | Before | After |
  |---|---|---|---|
  | undated, a subject each | 250 | 3,900 | 2,090 |
  | | 500 | 11,030 | 3,680 |
  | | 1,000 | 24,230 | 8,120 |
  | | 2,000 | not run | 13,070 |
  | dated, a subject each | 200 | 2,850 | 1,610 |
  | dated, one subject | 100 | 3,010 | 1,200 |
  | | 200 | 9,010 | 1,510 |
  | | 400 | 33,040 | 3,660 |
  | | 800 | not run | 7,110 |

  | Other work | Before | After |
  |---|---|---|
  | 500 claims in one transaction | 1,690 | 1,380 |
  | 2,000 claims in one transaction | 9,480 | 3,990 |
  | rerun of 500 undated, nothing changed | 965 | 113 |
  | rerun of 200 dated, nothing changed (3 rounds) | 50.0 | 51.5 |
  | one new fact and its conclusion (5 rounds) | 14.9 | 14.5 |

  After, twice the conclusions cost twice the time. Four causes, each a
  read repeated for every conclusion: the table of the transaction's own
  writes, rebuilt after every write; the overlap and membership checks,
  which read all of a subject's claims for each new one and compared all
  pairs; a claim looked up by its key among all its subject's; and a
  goal that binds both of a claim's ends, which read all its subject's.
  `cost-*` in the spacetime suite and `rc-*` in the rules suite hold
  each by counting reads, not time.
- **#10056, the manager lock tried before a sleep**
  (`bench-commit-writers`, in `run-perf`; alone at normal scale with
  `PERF_SCALE=normal tests/perf/run-bench.sh bench-commit-writers`,
  and `LOCK_TRIES=0` for the plain lock or `LOCK_TRIERS=N` for N
  threads trying at a time). 1, 4 and 16 writers, each editing a node
  of its own, 8,000 commits in all. SBCL 2.6.6, 2026-12-24, at a92e106,
  the plain lock and each limit by turns, three rounds, mean; commits
  a second.

  | Machine | Threads that may try | 1 writer | 4 writers | 16 writers |
  |---|---|---|---|---|
  | `linux-xeon-1`, 32 cores, idle | none | 3,935 | 2,485 | 1,363 |
  | | 1 | 4,022 | 3,649 | 1,599 |
  | | **2** | 4,082 | 5,381 | 1,859 |
  | | 4 | 4,028 | 5,734 | 1,896 |
  | | 16 | 4,110 | 5,644 | 4,485 |
  | `linux-i7-1`, 4 cores and 8 threads, idle | none | 5,292 | 4,753 | 4,488 |
  | | 1 | 5,122 | 5,958 | 5,677 |
  | | **2** | 5,179 | 7,402 | 5,618 |
  | | 4 | 5,127 | 7,843 | 3,824 |
  | | 16 | 5,064 | 8,005 | 3,350 |
  | `linux-xen-1`, 30 cores, load 29 (two rounds) | none | 1,818 | 1,716 | 1,624 |
  | | 1 | 1,830 | 2,054 | 1,864 |
  | | **2** | 1,850 | 2,252 | 1,882 |
  | | 4 | 1,792 | 2,240 | 1,369 |
  | | 30 | 1,791 | 2,224 | 1,209 |

  Two, the default, is never slower than the plain lock beyond the
  noise of one writer's rate. Where every
  writer has a core of its own, letting all of them try is 2.4 times
  faster again with 16 writers (`linux-xeon-1`), and where they have
  not, it is slower than the plain lock. The gain comes when nobody
  sleeps on the lock at all: four trying is no better than two. Until
  the lock finds its own limit (#10063), an application that knows its
  machine sets `*lock-triers*`.

- **#10063, a sleeper on the manager lock is not passed for ever**
  (`WRITERS=16 tests/perf/run-bench.sh lock-waits`, a script of its
  own; `LOCK_PLAIN=1` for the lock as it was before #10056,
  `LOCK_TRIES=0` for nobody trying, `LOCK_TRIERS=N`, `LOCK_PATIENCE=N`,
  `LOCK_FLOOR=N` and `LOCK_KEEP=SECONDS`). 16 writers, each editing a
  node of its own, and one thread that only begins and ends
  transactions, for 4 s; a wait is the time a thread that does not
  hold the lock takes to get it. SBCL 2.6.6, 2026-12-25, at 94e9e48,
  the settings by turns, three rounds (four on `linux-i7-1`), mean; a
  store with a buffer pool of 4,000 (#10070).

  | Machine | The lock | Commits a second | Median wait, ms | 99th centile | 99.9th | Longest | The reader's 99th centile | Hand-overs a second |
  |---|---|---|---|---|---|---|---|---|
  | `linux-xeon-1`, 32 cores, idle | as before #10056 | 2,863 | 2.7 | 8.0 | 14.5 | 23.1 | 7.2 | - |
  | | nobody trying | 2,888 | 2.6 | 6.4 | 8.9 | 15.7 | 6.1 | 0 |
  | | **the default** | 2,665 | 0.9 | 10.5 | 11.6 | 15.9 | 10.3 | 2,191 |
  | | 16 trying | 4,421 | 1.1 | 8.2 | 14.0 | 30.9 | 8.4 | 0 |
  | `linux-i7-1`, 4 cores and 8 threads, idle | as before #10056 | 4,164 | 1.6 | 7.7 | 11.6 | 17.6 | 7.5 | - |
  | | nobody trying | 3,806 | 2.5 | 4.2 | 5.2 | 12.5 | 4.2 | 5 |
  | | **the default** | 5,457 | 0.4 | 3.3 | 5.0 | 13.2 | 3.3 | 4,499 |
  | | 16 trying | 2,976 | 0.5 | 10.4 | 12.5 | 16.2 | 10.3 | 1,813 |
  | `linux-xen-1`, 30 cores, load 18 | as before #10056 | 1,573 | 4.4 | 13.9 | 20.5 | 28.2 | 12.0 | - |
  | | nobody trying | 1,568 | 5.4 | 8.4 | 11.4 | 13.8 | 8.0 | 1 |
  | | **the default** | 1,864 | 1.2 | 10.4 | 12.9 | 15.1 | 10.3 | 1,538 |
  | | 16 trying | 1,626 | 1.4 | 17.7 | 30.4 | 46.5 | 15.9 | 656 |

  With 4 writers, commits a second and the 99th centile of a writer's
  wait in ms:

  | Machine | As before #10056 | Nobody trying | **The default** | 16 trying |
  |---|---|---|---|---|
  | `linux-xeon-1` | 2,982; 1.2 | 2,914; 1.3 | 4,554; 1.0 | 5,681; 0.8 |
  | `linux-i7-1` | 4,036; 1.4 | 4,066; 0.8 | 5,597; 0.8 | 6,651; 0.6 |
  | `linux-xen-1` | 1,560; 2.5 | 1,567; 2.1 | 1,923; 2.4 | 2,200; 2.1 |

  The default: two threads trying, a patience of twice the waiting
  threads, the lock kept for a sleeper for 10 ms. No reservation was
  withdrawn in any run. A hand-over is a release that kept the lock
  for a sleeper: with two trying there are about four to every five
  commits, which is what the shorter waits cost. On `linux-xeon-1`
  one round in three of each setting with at most two trying ran at
  about half the rate of the others (1,650 to 3,496 a second for the
  lock as it was), so its means there are within each other's noise;
  `bench-commit-writers`, without the reading thread, is steadier
  (below). Most runs that make over 4,000 commits a second have one
  garbage collection of about 15 ms in them, which is then the
  longest wait. A patience of four times the waiting threads, the
  first design, made the 99th centile 19.5 ms there (at b848d8d).

  `bench-commit-writers` at 94e9e48, 1, 4 and 16 writers, commits a
  second, mean of three:

  | Machine | Nobody trying | **The default** | 16 trying |
  |---|---|---|---|
  | `linux-xeon-1` | 4,091 / 2,868 / 1,428 | 4,032 / 5,705 / 1,929 | 4,128 / 5,957 / 4,766 |
  | `linux-i7-1` | 4,450 / 4,488 / 4,254 | 4,398 / 6,679 / 5,267 | 4,391 / 7,583 / 2,956 |

  How long the lock is kept for a sleeper (`LOCK_KEEP=SECONDS`; the
  default lock otherwise, 16 writers, at 51a0d1f): reservations
  withdrawn in 12 s on `linux-i7-1`, idle, and in 8 s on
  `linux-xen-1` at load 27.

  | `*lock-keep*` | `linux-i7-1` | `linux-xen-1` |
  |---|---|---|
  | 20 ms | 0 | 0 |
  | **10 ms** | 0 | 0 |
  | 5 ms | 0 | 10 |
  | 2 ms | 1 | 222 |

  The commits a second and the waits were the same at every limit and
  with none.

- **#10042, a commit that a time limit cannot cut** (at 88c93c2, against
  its base 57c15cf, of `windows-port`), 2026-12-24, both sides in turn.
  `bench-commit-steps`: one or 100 nodes to a commit, of a plain type or of
  one with a summing view, a unique slot and an ordered, a spatial and a
  vector index. In ms a commit.

  Processor time on `linux-xen-1`, SBCL 2.6.6, medians of nine batches,
  two rounds. Other sessions held the load near 35 on 30 cores, and wall
  times there varied by two.

  | | Before | After |
  |---|---|---|
  | 1 plain node | 0.67, 0.69 | 0.67, 0.62 |
  | 1 indexed node | 1.83, 1.85 | 1.72, 1.77 |
  | 100 plain nodes | 15.4, 17.0 | 15.7, 15.7 |
  | 100 indexed nodes | 103, 110 | 103, 104 |

  Wall time on `windows-1`, SBCL 2.6.11, three rounds.

  | | Before | After |
  |---|---|---|
  | 1 plain node | 8.5, 8.2, 8.3 | 2.8, 2.9, 2.8 |
  | 1 indexed node | 8.8, 9.1, 8.2 | 8.7, 8.8, 9.0 |
  | 100 plain nodes | 14.1, 13.6, 14.0 | 13.1, 13.3, 18.4 |
  | 100 indexed nodes | 65.8, 67.2, 64.8 | 65.7, 67.4, 72.5 |

  Holding the limits off costs nothing that shows. The one gain, plain
  one-node commits on Windows, is all in the call that deletes the log
  file: 6.2 ms before, 0.7 ms after (#10026). Why a commit of one indexed
  node does not gain it too is not known. Reports:
  `tests/perf/results/commit-steps-*`, which hold the wall times.

- **#10043, a commit that is planned before it takes effect** (at aa4ab48,
  against its base 67b17e2, of `windows-port`), 2026-12-24, both sides in
  turn. The bench of #10042, and 10,000 indexed nodes to a commit. In ms a
  commit.

  Processor time on `linux-xen-1`, SBCL 2.6.6, medians of nine batches (of
  two for 10,000 nodes), four rounds, at a load of 28 to 32 on 30 cores.

  | | Before | After |
  |---|---|---|
  | 1 plain node | 0.68, 0.68, 0.68, 0.59 | 0.67, 0.72, 0.67, 0.64 |
  | 1 indexed node | 1.85, 1.86, 1.86, 1.91 | 1.93, 1.91, 1.82, 1.81 |
  | 100 plain nodes | 16.4, 15.3, 17.1, 15.6 | 16.6, 17.3, 14.4, 18.0 |
  | 100 indexed nodes | 90.5, 85.7, 86.8, 90.6 | 57.1, 56.5, 58.9, 53.8 |
  | 10,000 indexed nodes | 9554, 9450, 9141, 9889 | 5867, 5706, 5666, 5532 |

  Wall time on `windows-1`, SBCL 2.6.11, three rounds.

  | | Before | After |
  |---|---|---|
  | 1 plain node | 3.0, 2.9, 2.9 | 2.9, 2.8, 2.8 |
  | 1 indexed node | 8.9, 8.9, 8.9 | 8.9, 8.9, 8.9 |
  | 100 plain nodes | 13.9, 17.4, 13.7 | 13.9, 14.9, 14.1 |
  | 100 indexed nodes | 65.9, 58.6, 66.4 | 41.3, 55.0, 44.3 |
  | 10,000 indexed nodes | 5722, 5689, 5716 | 3142, 3209, 3168 |

  A small commit costs what it did. One of many nodes in a view with a
  total costs about 40% less. The likely reason, not profiled: a total is
  now stored once a commit, not once a row. Reports:
  `tests/perf/results/commit-plan-*`, which hold the wall times.

- **#10091, the commit log on Windows** (at bc7433b, against dd1e827, the
  engine before #10077), 2026-12-26, on `windows-1`, SBCL 2.6.11, both sides
  in turn, three rounds. Short runs of about 30 s a side: 1,500 commits by
  one writer, 800 for each number of writers, 3,200 reads and writes, 300
  commits to each of eight graphs. In operations a second.

  | | Before | After |
  |---|---|---|
  | one node to a commit | 323, 323, 314 | 328, 332, 330 |
  | the same, `:relaxed` | | 1446, 1389, 1424 |
  | `commit-writers-1` | 364, 343, 357 | 322, 320, 321 |
  | `commit-writers-4` | 671, 645, 685 | 787, 842, 834 |
  | `commit-writers-16` | 608, 650, 611 | 1559, 1501, 1497 |
  | `concurrent-rw` | 1264, 1271, 1238 | 2542, 2494, 2570 |
  | eight graphs | 664, 628, 529 | 1262, 1271, 1245 |

  The flush that a commit now waits for costs about what the calls about
  its own file did. A lone writer's edits are about a tenth slower.
  Reports: `tests/perf/results/commit-log-*`.

- **#10081, the commit log against the engine before it**
  (`bench-commit-writers`, with `DURABILITY=strict`, `flushed` or
  `relaxed` for the store's level; `bench-slave-replication` and
  `bench-peer-sync` with `BENCH_SCALE=:normal`). SBCL 2.6.6, 2026-12-27,
  every side by turns, three rounds, mean. Before the log: c06161b,
  with the lock of #10056 and #10063. The log: 2edbba1, with the feed
  of #10078 in it. A flush is the median of 500 appends of 400 octets,
  each followed by `fdatasync`, on the disk the stores were on, that
  hour.

  | Machine | A flush |
  |---|---|
  | `linux-xeon-1`, 32 cores, load 1 to 2.5 | 0.12 ms |
  | `linux-i7-1`, 4 cores and 8 threads, load 0.7 | 0.9 ms |
  | `linux-xen-1`, 30 cores, load 18 to 28 | 0.5 ms, a hundredth over 1.9 ms |

  1, 4 and 16 writers, each editing a node of its own, 8,000 commits
  in all; commits a second:

  | Machine | Engine | Two threads trying, the default | Sixteen trying |
  |---|---|---|---|
  | `linux-xeon-1` | before the log | 4,161 / 5,384 / 2,680 | 4,185 / 5,920 / 4,300 |
  | | `:relaxed` | 7,814 / 7,195 / 1,996 | 7,024 / 8,211 / 6,264 |
  | | **`:flushed`** | 3,187 / 5,611 / 1,988 | 3,494 / 6,393 / 5,292 |
  | | `:strict` | 3,570 / 2,606 / 1,246 | 3,403 / 3,602 / 2,882 |
  | `linux-i7-1` | before the log | 5,004 / 6,591 / 5,235 | 4,853 / 6,882 / 2,436 |
  | | `:relaxed` | 8,370 / 8,515 / 6,713 | 8,506 / 10,057 / 3,110 |
  | | **`:flushed`** | 700 / 1,756 / 5,470 | 801 / 1,954 / 4,061 |
  | | `:strict` | 768 / 952 / 939 | 731 / 981 / 902 |
  | `linux-xen-1` | before the log | 1,938 / 2,432 / 2,097 | 1,966 / 2,557 / 1,880 |
  | | `:relaxed` | 3,559 / 3,127 / 2,542 | 3,543 / 3,302 / 2,142 |
  | | **`:flushed`** | 982 / 2,218 / 2,185 | 934 / 2,146 / 2,214 |
  | | `:strict` | 948 / 794 / 740 | 910 / 735 / 438 |

  On `linux-xeon-1`, the machine that decides, a lone writer makes 17
  to 23% fewer commits at the default level than before the log, and
  4 writers 4 to 8% more. 16 writers make as many with the default
  lock, where the lock and not the flush limits them: about 2,000 at
  every level but `:strict`, and before the log in two rounds of three
  (4,276, 2,025 and 1,740, the two rates #10063 saw there). With
  sixteen trying they make 1.2 times the rate before. A lone writer at
  `:strict` and at `:flushed` cannot be told apart: 3,187 to 3,570 over
  the two passes. `:relaxed` is 1.7 to 1.9 times the engine before for
  a lone writer. The design's prototype, which had every waiter trying
  and no recovery, made 3,750 / 7,740 / 6,296 with the flush after the
  lock: the built log is 7 to 17% under it.

  Where a flush takes 0.5 to 0.9 ms a lone writer makes about one
  commit to a flush: 700 to 980 a second, against 1,940 and 5,000
  before. 4 writers make 0.27 times the rate before on `linux-i7-1` and
  0.84 to 0.91 times on `linux-xen-1`; 16 writers as many as before or
  more on both.

  The log for a plain store alone, without the feed (cb488aa), at
  `:flushed` with the default lock: 3,387 / 5,657 / 2,032 on
  `linux-xeon-1`, 609 / 1,961 / 5,584 on `linux-i7-1`, 958 / 2,298 /
  2,201 on `linux-xen-1`: within the rounds' spread of the log with
  the feed.

  The feed from the log (#10078), cb488aa against 2edbba1, operations
  a second. A master's commit and a hub's commit of a pushed op now
  each wait for a flush; before, neither did.

  | | `linux-xeon-1` | `linux-i7-1` | `linux-xen-1` |
  |---|---|---|---|
  | `slave-live` | 1,323 to 1,120, -15% | 1,534 to 570, -63% | 532 to 456, -14% |
  | `peer-push-edit` | 2,037 to 1,624, -20% | 2,348 to 554, -76% | 973 to 583, -40% |
  | `peer-push-conflict` | 1,565 to 1,356, -13% | 2,112 to 555, -74% | 866 to 521, -40% |
  | `peer-push-new` | 1,104 to 1,202 | 1,709 to 584, -66% | 713 to 408, -43% |

  `peer-push-new` before the feed had one round of three at half the
  others' rate on `linux-xeon-1` (657, 1,326, 1,330); against the two
  it is -9%. `slave-catchup`, `peer-sync-first`, `peer-sync-idle` and
  `peer-sync-changed` moved by 8% at most on every machine but
  `slave-catchup` on `linux-xen-1` (+16%), and `peer-sync-purge` by 5%
  at most but on `linux-i7-1` (720 to 507, in two rounds of three).

  The replication benches' master and hub listened on loopback for
  these runs. Not measured: more writers than 16, `:strict` and
  `:relaxed` for the feed, a store with views or indexes. The raw
  lines are on the local branch `spike-durable-commit`,
  `spike/results-2026-12-27-*`.

- **#10098, one flush for a push** (`bench-peer-sync` and
  `bench-slave-replication`, `BENCH_SCALE=:normal`). SBCL 2.6.6,
  2026-12-28, both sides by turns in one build, three rounds, mean:
  the log as built (2edbba1), and the same with a push's re-homes
  waiting for no flush of their own, by a variable of the prototype
  (ba7d045, local branch `spike-room-ahead-10090`); the built change
  is that binding without the variable. A hub at `:flushed`.
  Operations a second; "before the log" is cb488aa from the entry
  above, a day earlier.

  | | `linux-xeon-1`, a flush 0.13 ms | `linux-i7-1`, 1.4 ms | `linux-xen-1`, 0.8 ms |
  |---|---|---|---|
  | `peer-push-edit` | 1,537 to 2,257, +47% (before the log 2,037) | 510 to 2,665, 5.2 times (2,348) | 564 to 1,104, +96% (973) |
  | `peer-push-conflict` | 1,215 to 1,672, +38% (1,565) | 576 to 2,556, 4.4 times (2,112) | 467 to 842, +80% (866) |
  | `peer-push-new` | 1,084 to 1,448, +34% (1,104) | 474 to 1,909, 4.0 times (1,709) | 430 to 771, +79% (713) |

  A push is now faster than before the log on `linux-xeon-1` and
  `linux-i7-1`, and as fast on `linux-xen-1`: the files' engine made a
  file for each op, and this one makes one flush for the push. The
  other measures, which push nothing, moved by 4% at most on
  `linux-xeon-1` and by 2% on `linux-i7-1`, but `peer-sync-first`
  there (632 to 581, -8%, within its rounds' spread of 572 to 657).
  `linux-xen-1`'s disk is shared and its rounds spread widely
  (`slave-live` 402, 463 and 88 on one side, 110, 445 and 88 on the
  other). The master and the hub listened on loopback.
  Not measured: a hub with forward rules, whose own commits after a
  re-home still wait for a flush; a `:strict` hub, which is as it was.

- **#10090, a segment's room ahead** (`bench-commit-writers`, with
  `DURABILITY=flushed` or `strict`, normal scale). SBCL 2.6.6,
  2026-12-28 and -29, two builds by turns, three rounds, mean: the
  log before the room (5864ad5) and with it (5774b77). The default
  lock. Commits a second for 1 / 4 / 16 writers:

  | Machine | Level | Before the room | With its room |
  |---|---|---|---|
  | `linux-xeon-1`, load 0.1 to 2.7 | **`:flushed`** | 3,425 / 5,333 / 1,947 | 5,305 / 7,195 / 1,915 |
  | | `:strict` | 3,486 / 2,522 / 1,232 | 5,088 / 4,980 / 1,531 |
  | `linux-i7-1`, load 0.6 to 3.6 | `:flushed` | 655 / 2,031 / 5,334 | 1,375 / 4,392 / 5,083 |
  | | `:strict` | 617 / 943 / 940 | 1,389 / 1,924 / 1,842 |
  | `linux-xen-1`, load 2.3 to 4 | `:flushed` | 525 / 397 / 565 | 1,747 / 2,674 / 1,444 |
  | | `:strict` | 349 / 250 / 187 | 1,820 / 1,335 / 802 |

  On `linux-xeon-1`, the machine that decides, a lone writer makes
  1.55 times the commits at the default level and four writers 1.35
  times: 27% and 34% more than before the log (4,161 and 5,384, the
  entry of #10081), where the log without its room made 17 to 23%
  fewer for a lone writer. Sixteen writers are as they were, about
  1,900 in every round of both sides: the lock limits them there, as
  that entry says. At `:strict` one writer makes 1.46 times the
  commits, four 1.97 times and sixteen 1.24 times. The rounds are
  close: a lone writer's at `:flushed` were 3,354 to 3,541 before and
  4,887 to 5,583 with the room.

  On `linux-i7-1` one writer and four make 2.1 and 2.2 times the
  commits at `:flushed`, and every count about twice at `:strict`.
  Sixteen writers at `:flushed` are as they were, within their rounds'
  spread (5,181, 5,662 and 5,158 before; 6,245, 5,536 and 3,469 with
  the room): there the lock limits them, not the flush. `linux-xen-1`'s
  disk is shared and was slow that night: its figures before the room
  are a quarter to a half of the same machine's a day earlier (982 /
  2,218 / 2,185, the entry of #10081), and one writer's rounds were
  272, 625 and 678. With the room its rounds were 1,598 to 1,853 for
  one writer and 2,400 to 2,864 for four.

  The main suite took 2,960 s with the room and 2,905 s before it on
  `linux-xen-1`, one run each, the first with twelve more tests.
  The prototype's figures are in the design's section 16
  (`docs/superpowers/specs/2026-12-24-durable-commit-log-design.md`):
  on `linux-xeon-1` it made 5,496 / 7,240 / 1,955 at `:flushed`, and
  the built code is within 4% of it. Not measured: `:relaxed`, which
  flushes nothing; the feed's benches; more writers than 16.

- **#10079, a memory graph on the commit log**
  (`bench-memory-commit-writers` and `bench-memory-journal-open`,
  `tests/perf/memory-commit-rate.lisp`, normal scale). SBCL 2.6.6,
  2026-12-29, two builds by turns, three rounds, mean: a memory graph
  before the log (ea3cd09), which wrote a `.txn` file for each commit
  and flushed nothing, and on the log (6a8dc63). `linux-xen-1` only,
  load 2.3 to 3.2. Commits a second for 1 / 4 / 16 writers:

  | | Commits a second |
  |---|---|
  | before the log | 3,293 / 3,623 / 1,639 |
  | **`:flushed`** | 2,283 / 3,576 / 2,259 |
  | `:relaxed` | 6,466 / 4,880 / 2,384 |
  | `:strict` | 1,965 / 1,864 / 1,272 |

  A lone writer makes 31% fewer commits at the default level: it pays
  a flush for each, about 0.3 ms here by its distance from `:relaxed`.
  Four writers make as many as before, sixteen 38% more. `:relaxed`
  is twice the rate before for a lone writer. The rounds of a lone
  writer at `:flushed` and at `:strict` spread widely on this shared
  disk (1,764 to 2,716, and 1,674 to 2,454); every other row's rounds
  are within 16% of each other.

  The open of a graph with 20,000 nodes in its image and 8,000 commits
  after it, seconds:

  | | Before the log | On the log |
  |---|---|---|
  | a plain graph | 3.17 | 1.46 |
  | a device | 3.54 | 1.77 |
  | a plain graph, after a checkpoint | 0.50 | 0.50 |
  | a device, after a checkpoint | 0.60 | 0.68 |

  One log is read in half the time of 8,000 files. A device's open
  after a checkpoint is 0.08 s slower: its log feeds, so the
  checkpoint retires none of it, and the open reads the 8,000 records
  through to leave them out (#10080 is to retire what is pushed).
  Not measured: `linux-xeon-1`, where a flush takes 0.03 ms and a
  store on disk gained from the log; a lazy graph; ECL.

- **#10080, an open reads a segment in pieces** (`bench-log-open`,
  `tests/perf/log-open-rate.lisp`, normal scale: the seconds
  `open-commit-log` takes for a log of 64 MiB). SBCL 2.6.6,
  2026-12-30, two builds by turns, three rounds, median and range:
  a record read with two calls, its head and its body (4403799), and
  the segment read in pieces of 1 MiB (7d83b5e). `linux-xen-1` only,
  busy with other work: load 17 on 30 cores.

  | Records with a body of | Two calls a record | In pieces |
  |---|---|---|
  | 150 octets (392,000 of them) | 3.38 (3.32 to 3.56) | 0.46 (0.39 to 0.53) |
  | 1,000 octets (66,000) | 0.93 (0.78 to 1.07) | 0.36 (0.32 to 0.37) |

  Seven times for small records, 2.6 times for large ones, where the
  CRC of the octets is most of what is left. The 256 MiB that a hub
  keeps by default (`*log-keep-size*`) so costs an open about 1.8 s
  of small records or 1.4 s of large ones here, where it was 11.5 s
  as first measured. Not measured: `linux-xeon-1`; a cold page cache
  (the log was written just before); ECL and CCL.
