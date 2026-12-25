#!/usr/bin/env bash
#
# Run the test-op of one or more ASDF systems of THIS checkout, each in
# its own fresh SBCL with the heap the suites need (CLAUDE.md, "Tests").
# One image per system: a suite's schema registers functors and types
# that another suite's tripwires count (the GUI's pinned functor
# inventory), so two suites in one image can fail where each alone is
# green, as CI runs them.
#
# Usage:
#   tests/run-system-tests.sh graph-db/query-test graph-db/gui-test
#
# Exits 0 when every system's test-op passed, 1 when one failed, did not
# load or ran no checks, 2 without an argument.  Each test-op errors on
# failure, so an error anywhere is the failing status.  ASDF passes a
# system without tests in silence: the checks are counted here.
# (graph-db/perf-test measures and has none.)

set -u

if [ "$#" -lt 1 ]; then
  echo "usage: $0 SYSTEM [SYSTEM...]" >&2
  exit 2
fi

HERE="$(cd "$(dirname "$0")/.." && pwd -P)"
. "$HERE/tests/env.sh"
export CL_SOURCE_REGISTRY="$(source_registry "$HERE")"

status=0
for system in "$@"; do
  echo "=== $system"
  sbcl --dynamic-space-size "$TEST_HEAP" --non-interactive \
    --load "$HERE/tests/features.lisp" \
    --eval '(require :asdf)' \
    --eval '(unless (find-package :ql)
              (let ((setup (merge-pathnames "quicklisp/setup.lisp"
                                            (user-homedir-pathname))))
                (when (probe-file setup) (load setup))))' \
    --eval "(ql:quickload \"$system\" :silent t)" \
    --eval "(asdf:test-system \"$system\")" 2>&1 |
    LC_ALL=C awk '{ print; fflush() }
                  /Did [1-9][0-9]* check/ { ran = 1 }
                  END { exit !ran }'
  results=("${PIPESTATUS[@]}")
  if [ "${results[0]}" -ne 0 ]; then
    status=1
  elif [ "${results[1]}" -ne 0 ] && [ "$system" != graph-db/perf-test ]; then
    echo "$system ran no checks"
    status=1
  fi
done
exit $status
