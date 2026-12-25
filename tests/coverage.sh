#!/usr/bin/env bash
#
# Run test systems under SBCL's sb-cover, one fresh image each, and
# write a coverage report for each (GH #601).
#
# Usage:
#   tests/coverage.sh [SYSTEM...]        # default: graph-db, the main suite
#
# Each report goes to $COVER_DIR/<system>/ (default
# ${TMPDIR:-/tmp}/graph-db-coverage/), with cover-index.html at its top,
# and the script prints its per-file summary.  tests/coverage-report.py
# reads a report: `summary DIR` for the table, `changed DIR BASE` for
# the forms no test ran in what a branch changed since BASE.
#
# COVER_SUITES, a space-separated list, runs only those suites of the main
# suite: for a platform where the whole does not pass (docs/windows.md).
#
# The instrumented FASLs live in a cache of their own ($COVER_CACHE,
# default ~/.cache/graph-db-coverage), kept between runs, so a checkout's
# ordinary build never loads them.  As with that build, never run two
# coverage runs of one checkout at once.
#
# Exits 1 when a system's tests failed (its report is still written) or
# no report was written.

set -u

HERE="$(cd "$(dirname "$0")/.." && pwd -P)"
. "$HERE/tests/env.sh"
# COVER_EXTRA_REGISTRY: more source-registry entries, each ended by a
# colon (a semicolon on Windows), for a dependency Quicklisp does not
# hold (CI's cl-temporal-extent).
export CL_SOURCE_REGISTRY="$(source_registry "$HERE" \
  "${COVER_EXTRA_REGISTRY:-}")"
export XDG_CACHE_HOME="${COVER_CACHE:-$HOME/.cache/graph-db-coverage}"
OUT="${COVER_DIR:-${TMPDIR:-/tmp}/graph-db-coverage}"

[ "$#" -eq 0 ] && set -- graph-db

status=0
for system in "$@"; do
  dir="$OUT/$(echo "$system" | tr '/' '-')"
  rm -rf "$dir"
  echo "=== $system -> $dir"
  COVER_SYSTEM="$system" COVER_OUT="$dir/" \
    sbcl --dynamic-space-size "$TEST_HEAP" --non-interactive \
      --load "$HERE/tests/features.lisp" \
      --load "$HERE/tests/coverage.lisp" || status=1
  if [ -f "$dir/cover-index.html" ]; then
    python3 "$HERE/tests/coverage-report.py" summary "$dir"
  else
    echo "no report for $system" >&2
    status=1
  fi
done
exit $status
