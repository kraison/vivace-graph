#!/usr/bin/env bash
#
# Benchmark the GUI's read routes against a fresh graph (GH #553).
# Usage: tests/perf/run-gui-routes-bench.sh [ITEMS]

set -euo pipefail

ITEMS="${1:-400000}"
HERE="$(cd "$(dirname "$0")/../.." && pwd -P)"
export CL_SOURCE_REGISTRY="$HERE//:"

sbcl --dynamic-space-size 16384 --non-interactive \
  --eval '(require :asdf)' \
  --eval '(unless (find-package :ql)
            (let ((setup (merge-pathnames "quicklisp/setup.lisp"
                                          (user-homedir-pathname))))
              (when (probe-file setup) (load setup))))' \
  --eval '(ql:quickload (list :graph-db/gui :drakma :usocket) :silent t)' \
  --load "$HERE/tests/perf/gui-routes-bench.lisp" \
  --eval "(graph-db.gui-bench:run-bench $ITEMS)"
