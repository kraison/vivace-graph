#!/usr/bin/env bash
# Run close-flush-bench.lisp against a checkout (GH #10118).
# Usage: tests/perf/close-flush-bench.sh CHECKOUT
set -u
if [ "$#" -lt 1 ] || [ ! -e "$1/graph-db.asd" ]; then
  echo "usage: $0 CHECKOUT" >&2
  exit 2
fi
HERE="$(cd "$(dirname "$0")/../.." && pwd -P)"
. "$HERE/tests/env.sh"
CHECKOUT="$(cd "$1" && pwd -P)"
export CL_SOURCE_REGISTRY="$(source_registry "$CHECKOUT")"
mkdir -p "$HOME/.cache/vg-close-bench"
SCRATCH="$(mktemp -d "$HOME/.cache/vg-close-bench/run-XXXXXX")"
export DIR="$SCRATCH/"
sbcl --dynamic-space-size 4096 --noinform --non-interactive \
  --eval '(require :asdf)' \
  --eval '(unless (find-package :ql)
            (let ((setup (merge-pathnames "quicklisp/setup.lisp"
                                          (user-homedir-pathname))))
              (when (probe-file setup) (load setup))))' \
  --load "$HERE/tests/perf/close-flush-bench.lisp" < /dev/null
STATUS=$?
case "$SCRATCH" in
  "$HOME"/.cache/vg-close-bench/run-*) rm -rf -- "$SCRATCH" ;;
esac
exit "$STATUS"
