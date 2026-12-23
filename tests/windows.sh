#!/usr/bin/env bash
#
# Run the suites that pass on Windows (tests/windows-suites.txt), each in
# an image of its own, one at a time (#10003).  CI has no Windows host, so
# this is run by hand after every merge (docs/windows.md).
#
# Loading the tests takes far longer than most suites, so one image loads
# them, is saved, and every suite starts from it.
#
# Usage:
#   tests/windows.sh             # the suites in the list
#   tests/windows.sh SUITE...    # these
#   tests/windows.sh --rest      # every other child of graph-db-suite
#
# Prints "ok SUITE (N checks)" or "FAILED SUITE (its log)".  Exits 0 when
# every suite passed and 1 when one did not, or does not exist.  --rest
# exits 0 whatever it finds: it says what could join the list.
#
# SUITE_JOBS sets how many run at once, SUITE_TIMEOUT the seconds one may
# take (default 1 and 900).  Five at once crashed Windows (docs/windows.md).
#
# A new store is 12 GB long, and a copy that loses its holes takes all of
# it: five filled a disk in half a minute.  So a suite stops when less
# than SUITE_MIN_FREE_GB is free (default 20), none starts below that, and
# each has a temporary folder of its own, deleted after it.

set -u
export LC_ALL=C

HERE="$(cd "$(dirname "$0")/.." && pwd -P)"
. "$HERE/tests/env.sh"
LIST="$HERE/tests/windows-suites.txt"
LOGS="$(mktemp -d "${TMPDIR:-/tmp}/graph-db-windows-XXXXXX")"

listed() { sed -e 's/#.*//' -e 's/[[:space:]]//g' -e '/^$/d' "$LIST"; }

# Left out of --rest: they copy whole stores without holes (#10009).
FILLS_THE_DISK="$(printf '%s\n' detach-suite system-restore-suite)"

rest=no
case "${1:-}" in
  --rest) rest=yes ;;
  "") set -- $(listed) ;;
esac

# This image also compiles what changed, alone: two builds of one tree at
# once corrupt its FASL cache.  And it names the suites, for --rest.
export CL_SOURCE_REGISTRY="$(source_registry "$HERE")"
export WINDOWS_CHILDREN="$(native_path "$LOGS")/children"
export RUN_SUITE_CORE="$(native_path "$LOGS")/test.core"
if ! sbcl --dynamic-space-size "$TEST_HEAP" --non-interactive \
     --load "$HERE/tests/features.lisp" \
     --eval '(require :asdf)' \
     --eval '(unless (find-package :ql)
               (load (merge-pathnames "quicklisp/setup.lisp"
                                      (user-homedir-pathname))))' \
     --eval '(asdf:load-system :graph-db/test)' \
     --eval '(with-open-file (out (uiop:getenv "WINDOWS_CHILDREN")
                                  :direction :output)
               (let ((top (find-symbol "GRAPH-DB-SUITE" "GRAPH-DB/TEST")))
                 (dolist (name (uiop:symbol-call
                                :fiveam :%test-names
                                (uiop:symbol-call :fiveam :tests
                                 (uiop:symbol-call :fiveam :get-test top))))
                   (format out "~(~A~)~%" name))))' \
     --eval '(sb-ext:save-lisp-and-die (uiop:getenv "RUN_SUITE_CORE"))' \
     >"$LOGS/build.log" 2>&1; then
  echo "FAILED to load graph-db/test ($LOGS/build.log)"
  exit 1
fi

if [ "$rest" = yes ]; then
  set -- $({ listed; echo "$FILLS_THE_DISK"; } | sort | comm -13 - <(tr -d '\r' <"$LOGS/children" | sort))
fi

# From the right: the first column may hold a user's name with a space.
# No answer counts as a full disk.
free_gb() {
  df -Pk "$LOGS" |
    awk 'NR == 2 {gb = int($(NF - 2) / 1048576)} END {print gb + 0}'
}

one() {
  local tmp="$LOGS/tmp-$1" low="" pid status
  if [ "$(free_gb)" -lt "$MIN_FREE_GB" ]; then
    echo "FAILED $1 (not run: less than $MIN_FREE_GB GB free)"
    return
  fi
  mkdir "$tmp"
  TMPDIR="$tmp" TEMP="$(native_path "$tmp")" TMP="$(native_path "$tmp")" \
    timeout "${SUITE_TIMEOUT:-900}" "$HERE/tests/run-suite.sh" "$1" \
    >"$LOGS/$1.log" 2>&1 &
  pid=$!
  while kill -0 "$pid" 2>/dev/null; do
    if [ "$(free_gb)" -lt "$MIN_FREE_GB" ]; then
      low=yes
      kill "$pid"
      break
    fi
    sleep 1
  done
  wait "$pid"
  status=$?
  # A stopped SBCL holds its files a moment longer.
  for _ in 1 2 3 4 5 6 7 8 9 10; do
    rm -rf "$tmp" 2>/dev/null && break
    sleep 1
  done
  if [ -n "$low" ]; then
    echo "FAILED $1 (stopped: less than $MIN_FREE_GB GB free)"
  elif [ "$status" -eq 124 ]; then
    # timeout's; what the log says after that is the folder going away.
    echo "FAILED $1 (stopped after ${SUITE_TIMEOUT:-900} s)"
  elif [ "$status" -eq 0 ]; then
    echo "ok $1 ($(sed -n 's/.*Did \([0-9]*\) check.*/\1/p' "$LOGS/$1.log" |
                   tail -1) checks)"
  else
    echo "FAILED $1 ($LOGS/$1.log)"
  fi
}
export -f one free_gb native_path
export HERE LOGS
export MIN_FREE_GB="${SUITE_MIN_FREE_GB:-20}"

printf '%s\n' "$@" | xargs -P "${SUITE_JOBS:-1}" -I{} bash -c 'one "$1"' _ {} |
  tee "$LOGS/verdict"

rm -f "$LOGS/test.core"
if grep -q '^FAILED' "$LOGS/verdict"; then
  [ "$rest" = yes ]
  exit
fi
rm -rf "$LOGS"
exit 0
