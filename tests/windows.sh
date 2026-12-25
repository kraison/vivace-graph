#!/usr/bin/env bash
#
# Run the suites and test systems that pass on Windows
# (tests/windows-suites.txt), each in an image of its own, one at a time
# (#10003).  CI has no Windows host, so this is run by hand after every
# merge (docs/windows.md).
#
# Loading the tests takes far longer than most suites, so one image loads
# them, is saved, and every suite starts from it.  A name with a "/" is a
# test system (graph-db/query-test): tests/run-system-tests.sh loads and
# runs it.
#
# Usage:
#   tests/windows.sh             # everything in the list
#   tests/windows.sh NAME...     # these suites and systems
#   tests/windows.sh --rest      # every other child of graph-db-suite
#
# Prints "ok NAME (N checks)" or "FAILED NAME (its log)".  Exits 0 when
# every one passed and 1 when one did not, does not exist, checks nothing
# or never came to an end, or when there is none to run.  --rest exits 0
# whatever it finds: it says what could join the list.
#
# SUITE_JOBS sets how many suites run at once, SUITE_TIMEOUT the seconds
# one name may take (default 1 and 900).  Five at once crashed Windows
# (docs/windows.md).  Systems run after them, never two at once: each
# compiles its own files.
#
# A new store is 12 GB long, and a copy that loses its holes takes all of
# it: five filled a disk in half a minute.  So a suite stops when less
# than SUITE_MIN_FREE_GB is free (default 20), none starts below that, and
# each has a temporary folder of its own, deleted after it.

set -u
# Not C: cygpath then drops the letters outside ASCII from a path.
export LC_ALL=C.UTF-8

HERE="$(cd "$(dirname "$0")/.." && pwd -P)"
. "$HERE/tests/env.sh"
LIST="$HERE/tests/windows-suites.txt"
LOGS="$(mktemp -d "${TMPDIR:-/tmp}/graph-db-windows-XXXXXX")"

listed() { sed -e 's/#.*//' -e 's/[[:space:]]//g' -e '/^$/d' "$LIST"; }

rest=no
case "${1:-}" in
  --rest) rest=yes ;;
  "") set -- $(listed) ;;
esac

suites=()
systems=()
for name in "$@"; do
  case "$name" in
    --rest) ;;
    */*) systems+=("$name") ;;
    *) suites+=("$name") ;;
  esac
done

# This image also compiles what changed, alone: two builds of one tree at
# once corrupt its FASL cache.  And it names the suites, for --rest.  Its
# bare name: tests/env.sh says why.
build_image() {
  cd "$LOGS" && sbcl --dynamic-space-size "$TEST_HEAP" --non-interactive \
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
    --eval '(sb-ext:save-lisp-and-die (uiop:getenv "RUN_SUITE_CORE"))'
}

export CL_SOURCE_REGISTRY="$(source_registry "$HERE")"
export WINDOWS_CHILDREN="$(native_path "$LOGS")/children"
export RUN_SUITE_CORE=test.core
if [ "$rest" = yes ] || [ "${#suites[@]}" -gt 0 ]; then
  if ! (build_image) >"$LOGS/build.log" 2>&1; then
    echo "FAILED to load graph-db/test ($LOGS/build.log)"
    exit 1
  fi
fi

if [ "$rest" = yes ]; then
  suites=($(listed | sort | comm -13 - <(tr -d '\r' <"$LOGS/children" | sort)))
fi

# From the right: the first column may hold a user's name with a space.
# No answer counts as a full disk.
free_gb() {
  df -Pk "$LOGS" |
    awk 'NR == 2 {gb = int($(NF - 2) / 1048576)} END {print gb + 0}'
}

one() {
  local file="${1//\//-}" run=run-suite.sh low="" log tmp pid status
  case "$1" in */*) run=run-system-tests.sh ;; esac
  log="$LOGS/$file.log"
  tmp="$LOGS/tmp-$file"
  if [ "$(free_gb)" -lt "$MIN_FREE_GB" ]; then
    echo "FAILED $1 (not run: less than $MIN_FREE_GB GB free)"
    return
  fi
  mkdir "$tmp"
  (cd "$LOGS" &&
   TMPDIR="$tmp" TEMP="$(native_path "$tmp")" TMP="$(native_path "$tmp")" \
     exec timeout "${SUITE_TIMEOUT:-900}" "$HERE/tests/$run" "$1") \
    >"$log" 2>&1 &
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
    echo "ok $1 ($(sed -n 's/.*Did \([0-9]*\) check.*/\1/p' "$log" |
                   tail -1) checks)"
  else
    echo "FAILED $1 ($log)"
  fi
}
export -f one free_gb native_path
export HERE LOGS
export MIN_FREE_GB="${SUITE_MIN_FREE_GB:-20}"

{
  if [ "${#suites[@]}" -gt 0 ]; then
    printf '%s\n' "${suites[@]}" |
      xargs -P "${SUITE_JOBS:-1}" -I{} bash -c 'one "$1"' _ {}
  fi
  for system in ${systems[@]+"${systems[@]}"}; do
    one "$system"
  done
} | tee "$LOGS/verdict"

rm -f "$LOGS/test.core"
# xargs stops when what it runs is killed, and says so only here.
missed="$(for name in ${suites[@]+"${suites[@]}"} \
                      ${systems[@]+"${systems[@]}"}; do
  awk -v name="$name" '$2 == name {seen = 1} END {exit !seen}' \
    "$LOGS/verdict" || echo "FAILED $name (it has no verdict)"
done)"
if [ -n "$missed" ]; then
  printf '%s\n' "$missed" | tee -a "$LOGS/verdict"
elif ! [ -s "$LOGS/verdict" ]; then
  echo "FAILED: nothing to run" | tee -a "$LOGS/verdict"
fi
if grep -q '^FAILED' "$LOGS/verdict"; then
  [ "$rest" = yes ]
  exit
fi
rm -rf "$LOGS"
exit 0
