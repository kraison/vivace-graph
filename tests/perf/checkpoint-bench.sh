#!/usr/bin/env bash
# Run checkpoint-bench.lisp against a checkout (GH #10119).
# Usage: tests/perf/checkpoint-bench.sh CHECKOUT [SCRATCH-PARENT]
# Env: NODES, how many nodes the store holds (500000).
set -u
if [ "$#" -lt 1 ] || [ ! -e "$1/graph-db.asd" ]; then
  echo "usage: $0 CHECKOUT [SCRATCH-PARENT]" >&2
  exit 2
fi
HERE="$(cd "$(dirname "$0")/../.." && pwd -P)"
. "$HERE/tests/env.sh"
CHECKOUT="$(cd "$1" && pwd -P)"
export CL_SOURCE_REGISTRY="$(source_registry "$CHECKOUT")"
PARENT="${2:-$HOME/.cache/vg-checkpoint-bench}"
mkdir -p "$PARENT"
SCRATCH="$(mktemp -d "$PARENT/run-XXXXXX")"
export DIR="$SCRATCH/"
sbcl --dynamic-space-size 8192 --noinform --non-interactive \
  --eval '(require :asdf)' \
  --eval '(unless (find-package :ql)
            (let ((setup (merge-pathnames "quicklisp/setup.lisp"
                                          (user-homedir-pathname))))
              (when (probe-file setup) (load setup))))' \
  --load "$HERE/tests/perf/checkpoint-bench.lisp" < /dev/null
STATUS=$?
case "$SCRATCH" in
  "$PARENT"/run-*) rm -rf -- "$SCRATCH" ;;
esac
exit "$STATUS"
