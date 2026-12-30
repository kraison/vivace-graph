#!/usr/bin/env bash
#
# Run one Prolog bench function of THIS checkout alone, at small scale, in
# one fresh SBCL (GH #45).  The bench runs under the same bindings
# run-prolog-bench makes (system directory, null system clock).
#
# Usage:
#   tests/perf/run-bench.sh run-prolog-bench          # all five cases
#   tests/perf/run-bench.sh bench-clause-assert       # one case
#
# bench-commit-steps and the replication benches take BENCH_SCALE=:normal
# for numbers to keep.
#
# Exits 0 when the call returns, 1 on an unhandled error or a failed load,
# 2 without an argument or with a FUNCTION this script does not know.

set -u

if [ "$#" -lt 1 ]; then
  echo "usage: $0 FUNCTION" >&2
  exit 2
fi

if [ "$1" = lock-waits ]; then
  # A script of its own, not a bench function: tests/perf/lock-waits.lisp.
  HERE="$(cd "$(dirname "$0")/../.." && pwd -P)"
  export CL_SOURCE_REGISTRY="$HERE//:"
  exec sbcl --dynamic-space-size 8192 --noinform --non-interactive \
    --eval '(require :asdf)' \
    --eval '(unless (find-package :ql)
              (let ((setup (merge-pathnames "quicklisp/setup.lisp"
                                            (user-homedir-pathname))))
                (when (probe-file setup) (load setup))))' \
    --load "$HERE/tests/perf/lock-waits.lisp" < /dev/null
fi

case "$1" in
  run-prolog-bench)
    CALL="(graph-db/perf-test::run-prolog-bench :scale :small)" ;;
  bench-clause-assert | bench-clause-assert-10k \
  | bench-guarded-shape-repeat | bench-recursive-ring \
  | bench-change-feed-cursor | bench-graph-predicates \
  | bench-traced-k-hop | bench-tabled-chain | bench-if-else-tail \
  | bench-inference-loop)
    CALL="(graph-db/perf-test::run-prolog-bench :scale :small :only 'graph-db/perf-test::$1)" ;;
  bench-valid-at-page)
    CALL="(graph-db/perf-test::run-perf-only \
'graph-db/perf-test::bench-valid-at-page :scale :small)" ;;
  bench-valid-at-open)
    CALL="(graph-db/perf-test::run-perf-only \
'graph-db/perf-test::bench-valid-at-open :scale :small)" ;;
  bench-commit-writers)
    # PERF_SCALE=normal for a measurement; LOCK_TRIES=0 for the plain
    # lock; LOCK_TRIERS=N for N threads trying at a time (GH #10056);
    # DURABILITY=strict, flushed or relaxed for the store's level (GH
    # #10081).
    CALL="(progn ${LOCK_TRIES:+(setf graph-db::*lock-tries* $LOCK_TRIES)} \
${LOCK_TRIERS:+(setf graph-db::*lock-triers* $LOCK_TRIERS)} \
${DURABILITY:+(setf graph-db/perf-test::*perf-durability* :$DURABILITY)} \
(graph-db/perf-test::run-perf-only \
'graph-db/perf-test::bench-commit-writers :scale :${PERF_SCALE:-small}))" ;;
  bench-memory-commit-writers | bench-memory-journal-open)
    # A memory graph's twin (GH #10079): PERF_SCALE and DURABILITY as
    # above; an engine before that issue takes no DURABILITY.
    CALL="(progn \
${DURABILITY:+(setf graph-db/perf-test::*perf-durability* :$DURABILITY)} \
(graph-db/perf-test::run-perf-only \
'graph-db/perf-test::$1 :scale :${PERF_SCALE:-small}))" ;;
  bench-log-open)
    # An open of a commit log of 64 MiB (GH #10080): PERF_SCALE=normal.
    CALL="(graph-db/perf-test::run-perf-only \
'graph-db/perf-test::bench-log-open :scale :${PERF_SCALE:-small})" ;;
  bench-claim-writes)
    CALL="(graph-db/perf-test::run-perf-only \
'graph-db/perf-test::bench-claim-writes :scale :small)" ;;
  bench-count-commits)
    CALL="(graph-db/perf-test::run-perf-only \
'graph-db/perf-test::bench-count-commits :scale :small)" ;;
  bench-commit-steps)
    CALL="(graph-db/perf-test::run-perf-only \
'graph-db/perf-test::bench-commit-steps :scale ${BENCH_SCALE:-:small})" ;;
  bench-count-rebuild)
    CALL="(graph-db/perf-test::run-perf-only \
'graph-db/perf-test::bench-count-rebuild :scale :small)" ;;
  bench-rule-first-compile)
    CALL="(graph-db/perf-test::run-perf-only \
'graph-db/perf-test::bench-rule-first-compile :scale :small)" ;;
  bench-union-forward-step)
    CALL="(graph-db/perf-test::run-perf-only \
'graph-db/perf-test::bench-union-forward-step :scale :small)" ;;
  bench-sequenced-full-pass | bench-sequenced-forward-step \
  | bench-blocked-full-pass | bench-blocked-forward-step)
    CALL="(graph-db/perf-test::run-perf-only \
'graph-db/perf-test::$1 :scale :small)" ;;
  run-replication-bench)
    CALL="(graph-db/perf-test::run-replication-bench \
:scale ${BENCH_SCALE:-:small})" ;;
  bench-slave-replication | bench-peer-sync | bench-view-walk)
    CALL="(graph-db/perf-test::run-replication-bench \
:scale ${BENCH_SCALE:-:small} :only '(graph-db/perf-test::$1))" ;;
  *)
    echo "unknown FUNCTION: $1" >&2
    exit 2 ;;
esac

HERE="$(cd "$(dirname "$0")/../.." && pwd -P)"
. "$HERE/tests/env.sh"
export CL_SOURCE_REGISTRY="$(source_registry "$HERE")"

exec sbcl --dynamic-space-size "$TEST_HEAP" --non-interactive \
  --eval '(require :asdf)' \
  --eval '(unless (find-package :ql)
            (let ((setup (merge-pathnames "quicklisp/setup.lisp"
                                          (user-homedir-pathname))))
              (when (probe-file setup) (load setup))))' \
  --eval '(ql:quickload "graph-db/perf-test" :silent t)' \
  --eval "$CALL"
