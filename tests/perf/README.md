# tests/perf/ — the throughput benchmark suite

System `graph-db/perf-test`. Answers **"did it get slower?"** — throughput
trends over time. It does not tell you *why* something is slow; that is the
`profiling/` harness (`graph-db/profiler`). The split, and how to run each,
is Chapter 19 of `docs/vivace-graph-v3-doc.org`.

```
sbcl --dynamic-space-size 16384
```

```lisp
(ql:quickload :graph-db/perf-test)
(graph-db/perf-test:run-perf :tag "my-tag")
```

Measurement-only by default: `run-perf` always returns T and writes a report
file (path printed at the end). Regression *gating* is the separate
`check-perf` / `bless-perf-baseline` step — the ritual, tolerance bands and
release wiring are in `docs/perf-baselines.md` (GH #253).

## What lives here

- `suite.lisp` — harness: scale knob, report schema/IO, `compare-perf`, and
  `*perf-suite-generation*` (see below).
- `benchmarks.lisp` — the benches themselves; `run-perf` is the entry point.
- `check.lisp` — `check-perf` + `bless-perf-baseline` (GH #253).
- `check-tests.lisp` — FiveAM tests for the checker (run by the main suite).
- `bplus-bench.lisp` — B+ tree vs skip-list side-by-side (`graph-db::bplus-bench`).
- `spacetime-bench.lisp` — edges-under-claims write/sweep/read measurement
  (GH #372).
- `rules-bench.lisp` — paging a claim namespace by key through the guarded
  runner, first page against last (GH #451); and the validity route's before
  case: a page valid at an instant against the closed history ahead of it,
  the same page against the open claims with no history, and what a claim
  write and a validity close cost (GH #499); and what the drain that
  first compiles a forward rule costs per goal of its body (GH #505,
  `tests/perf/run-bench.sh bench-rule-first-compile`).
- `prolog-bench.lisp` — the Prolog Engine 5.0 before-and-after cases (GH
  #45), one per performance unit of the 5.0 scope; and `bench-if-else-tail`
  (GH #507), run alone with `tests/perf/run-bench.sh bench-if-else-tail`.
- `replication-bench.lisp` — a master streaming to a slave, a device's
  syncs with its hub, and view walks and rebuilds (GH #574). The second
  end of a replication bench is a child image started from this checkout,
  as in the two-process tests; `run-replication-bench` sets the system
  directory rather than binding it, for the replication threads. One
  bench alone: `tests/perf/run-bench.sh bench-peer-sync` (or
  `bench-slave-replication`, `bench-view-walk`, `run-replication-bench`).
- `bench-commit-writers` (in `benchmarks.lisp`, GH #10056) — 1, 4 and 16
  writers that do not conflict: what the manager lock costs. Alone:
  `PERF_SCALE=normal tests/perf/run-bench.sh bench-commit-writers`, with
  `LOCK_TRIES=0` for the plain lock or `LOCK_TRIERS=N`, and
  `DURABILITY=strict`, `flushed` or `relaxed` for the store's level
  (GH #10081).
- `lock-waits.lisp` — how long one thread waits for the manager lock
  (GH #10063): `WRITERS=16 tests/perf/run-bench.sh lock-waits`, a script
  of its own, not in `run-perf`.
- `run-bench.sh` — one bench function alone at small scale in a fresh
  SBCL, e.g. `tests/perf/run-bench.sh run-prolog-bench` (GH #45).
- `variance.py` — run-to-run variance analysis over report files.
- `results/` — committed report files (see below).

## Generations, and the one comparison rule

Every report is stamped with the host's alias, impl, scale and **suite
generation** (`*perf-suite-generation*` in `suite.lisp`, bumped whenever a
change alters an existing bench's work or labels). The alias is set with
`VG_PERF_HOST`, or the first line of `~/.config/vivace-graph/perf-host`; a
machine with neither stamps `unnamed-host`. **Never compare reports across
suite generations or hosts** — `check-perf` refuses to; such a diff is a
setup mistake, not a perf result.

## results/

- `baseline-<host>-g<gen>.report` — the blessed baselines `check-perf` gates
  against; `<host>` is the host's alias (see above), and each is committed
  via reviewed diff only (`docs/perf-baselines.md`).
- `release-<tag>-<host>-r<N>.report` + `release-comparison-<date>.md` — the
  release-measurement records: each tag runs its *own* suite and only
  verified-identical benches are compared (the intersection method — the
  comparison doc is the worked example and recipe).
- Everything else is historical runs (2.1.1/3.0 A-B, MVCC phases), kept as
  the record their era's analysis cites.
