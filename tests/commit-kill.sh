#!/usr/bin/env bash
#
# Kill a process before each step of a commit in turn, and see in a new
# process that the store has all of the commit or nothing of it (GH
# #10029).  The FiveAM tests of tests/commit-steps-tests.lisp put a fault
# there; this is the real thing, a SIGKILL.
#
# Usage:
#   tests/commit-kill.sh [FIRST [LAST]]     # default: every step
#
# Each round fills a store, starts a commit that stops before step ROUND
# and says so, kills it, then opens the store and prints a CHECK line.  It
# exits 0 only when the store reads as before the commit when it was killed
# before its record was appended, and as after it in every other round.
#
# CK_LEVEL, strict, flushed or relaxed, is the store's level (default: the
# engine's, flushed).  A strict commit has one step more, its flush under
# the lock.  The check also reads the commit log: it holds the record of
# the commit when the commit took effect, and no other, and its last id
# is the highest applied (GH #10077).
#
# CK_ROLE, plain, master, slave, hub or device, is the store's role
# (default plain).  A master, a hub and a device commit as a plain store
# does, a peer with one step more, the record of its op; a slave's
# commit is a record that its master sends, which the writer plays (GH
# #10078).  memory, memory-hub and memory-device are a memory graph's
# three: the check opens its image and its log (GH #10079).
#
# CK_CHECKPOINT=1, for a memory role: the rounds are the steps of a
# checkpoint that comes after an image and a commit, and every round's
# store reads as after the commit.
#
# CK_RETIRE=1: the store's segments hold a record each and it keeps none
# for a reader that is away, so its log's thread lets go of the fill's
# record while the commit is killed; with CK_CHECKPOINT a memory hub's
# and a memory device's checkpoint retires too.  The check reads the log
# as the kill left it: it holds every record above where it starts (GH
# #10080).
#
# CK_JOBS sets how many rounds run at once (default 1; on Windows leave it,
# see docs/windows.md).  The scratch stores go under
# ${TMPDIR:-/tmp}/graph-db-commit-kill-* and are removed at the end, unless
# a round failed: then they are kept.

set -u

HERE="$(cd "$(dirname "$0")/.." && pwd -P)"
. "$HERE/tests/env.sh"
export CL_SOURCE_REGISTRY="$(source_registry "$HERE")"

TOP="$(mktemp -d "${TMPDIR:-/tmp}/graph-db-commit-kill-XXXXXX")"
temp_folder "$TOP"
export HERE TOP
export CK_REFERENCE="$(native_path "$TOP")/reference"

# The engine is in this image, so every process makes the same node ids
# (#10028): no round makes nodes in two of them.
# By its bare name: tests/env.sh says why.
if ! (cd "$TOP" &&
     sbcl --dynamic-space-size "$TEST_HEAP" --non-interactive \
     --load "$HERE/tests/features.lisp" \
     --eval '(require :asdf)' \
     --eval '(unless (find-package :ql)
               (load (merge-pathnames "quicklisp/setup.lisp"
                                      (user-homedir-pathname))))' \
     --eval '(asdf:load-system :graph-db/test)' \
     --eval '(sb-ext:save-lisp-and-die "test.core")') \
     > "$TOP/image.log" 2>&1
then
  echo "graph-db/test could not be loaded"
  tail -20 "$TOP/image.log"
  exit 1
fi

# exec, so that a backgrounded run's $! is SBCL itself.
run () {
  cd "$TOP" || exit 1
  exec sbcl --core test.core \
       --dynamic-space-size 2048 --non-interactive \
       --load "$(native_path "$HERE/tests/commit-kill.lisp")"
}

round () {
  local n="$1" dir="$TOP/$1" log="$TOP/writer-$1.log" writer line
  mkdir -p "$dir"
  export CK_STEP="$n" CK_ROOT="$(native_path "$dir")/"
  (CK_MODE=write run) > "$log" 2>&1 &
  writer=$!
  for _ in $(seq 1 1200); do
    grep -q '^STOPPED\|^DONE' "$log" 2>/dev/null && break
    kill -0 "$writer" 2>/dev/null || break
    sleep 0.1
  done
  if ! grep -q '^STOPPED' "$log" 2>/dev/null; then
    echo "round $n: FAILED, the writer did not stop ($log)"
    kill -9 "$writer" 2>/dev/null
    return
  fi
  if [ "$(program_of "$writer")" != sbcl ]; then
    echo "round $n: FAILED, process $writer is not the writer's SBCL"
    return
  fi
  kill -9 "$writer" 2>/dev/null
  wait "$writer" 2>/dev/null
  (CK_MODE=check run) > "$TOP/checker-$n.log" 2>&1
  line="$(grep '^CHECK' "$TOP/checker-$n.log" | tr -d '\r')"
  case "$line" in
    *" state=before wanted=before "*" log=ok"|\
    *" state=after wanted=after "*" log=ok")
      echo "round $n: $line"
      rm -rf "$dir" ;;
    *) echo "round $n: FAILED ${line:-, no CHECK line ($TOP/checker-$n.log)}" ;;
  esac
}
export -f run round native_path program_of

mkdir "$TOP/reference-store"
steps="$( (export CK_ROOT="$(native_path "$TOP/reference-store")/"
           CK_MODE=reference run) 2>"$TOP/reference.log" |
         tr -d '\r' | sed -n 's/^STEPS //p')"
if [ -z "$steps" ]; then
  echo "a commit that is not killed did not work ($TOP/reference.log)"
  exit 1
fi

rounds="$(seq "${1:-1}" "${2:-$steps}")"
printf '%s\n' "$rounds" |
  xargs -P "${CK_JOBS:-1}" -I{} bash -c 'round "$1"' _ {} | tee "$TOP/verdict"

# xargs stops when what it runs is killed: every round needs its line.
for n in ${rounds:-none}; do
  grep -q "^round $n: " "$TOP/verdict" ||
    echo "round $n: FAILED, it has no verdict" | tee -a "$TOP/verdict"
done
if grep -q FAILED "$TOP/verdict"; then
  echo "kept: $TOP"
  exit 1
fi
rm -rf "$TOP"
