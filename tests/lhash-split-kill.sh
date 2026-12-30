#!/usr/bin/env bash
#
# Kill a process inside a linear hash's split, at one chosen store
# after another, and look in a new process for every entry it had put
# (GH #543).  The FiveAM tests copy the table's files at each store,
# as a kill there would leave them; this is the real thing, a SIGKILL
# of a process stopped inside the split.
#
# Usage:
#   tests/lhash-split-kill.sh [FIRST [LAST]]     # default 1 40
#
# Each round makes a table, starts a writer that stops at store ROUND
# of its splits and says so, kills it, then opens the table and prints
# a CHECK line.  It exits 0 only when no round lost an entry, walked
# fewer than were put, or found a stray.  A writer that finishes
# before its store is reached ends the run: there is no such store.
#
# LK_TREE names another checkout to load graph-db from, as KJ_TREE
# does for count-journal-kill.sh: a release before the fix loses
# entries here.  The scratch tables go under
# ${TMPDIR:-/tmp}/graph-db-lhash-kill-* and are removed at the end,
# unless a round failed: then they are kept.

set -u

FIRST="${1:-1}"
LAST="${2:-40}"
HERE="$(cd "$(dirname "$0")/.." && pwd -P)"
TREE="${LK_TREE:-$HERE}"
. "$HERE/tests/env.sh"
export CL_SOURCE_REGISTRY="$(source_registry "$TREE")"

bad=0
TOP="$(mktemp -d "${TMPDIR:-/tmp}/graph-db-lhash-kill-XXXXXX")"
trap '[ "$bad" = 0 ] && rm -rf "$TOP"' EXIT
temp_folder "$TOP"

# exec, so that a backgrounded run's $! is SBCL itself.
run () {
  cd "$TOP" || exit 1
  exec sbcl --core libraries.core \
       --dynamic-space-size 2048 --non-interactive \
       --load "$(native_path "$HERE/tests/lhash-split-kill.lisp")"
}

if ! library_image "$TREE" "$TOP/libraries.core" > "$TOP/image.log" 2>&1
then
  echo "the libraries could not be loaded"
  tail -20 "$TOP/image.log"
  exit 1
fi

for round in $(seq "$FIRST" "$LAST"); do
  mkdir -p "$TOP/$round"
  export LK_ROOT="$(native_path "$TOP/$round")/"
  log="$TOP/writer-$round.log"
  (LK_MODE=write LK_STOP="$round" run) > "$log" 2>&1 &
  writer=$!
  for _ in $(seq 1 1200); do
    grep -q '^STOPPED\|^DONE' "$log" 2>/dev/null && break
    kill -0 "$writer" 2>/dev/null || break
    sleep 0.1
  done
  if grep -q '^DONE' "$log" 2>/dev/null; then
    wait "$writer" 2>/dev/null
    echo "round $round: the writer's splits have $(sed -n 's/^DONE //p' "$log") stores; done"
    break
  fi
  if ! grep -q '^STOPPED' "$log" 2>/dev/null; then
    echo "round $round: the writer did not stop"
    tail -5 "$log"
    bad=1
    break
  fi
  entries="$(sed -n 's/^STOPPED //p' "$log")"
  if [ "$(program_of "$writer")" != sbcl ]; then
    echo "round $round: process $writer is not the writer's SBCL"
    bad=1
    break
  fi
  kill -9 "$writer" 2>/dev/null
  wait "$writer" 2>/dev/null
  line="$( (LK_MODE=check LK_ENTRIES="$entries" run) 2>&1 | grep '^CHECK')"
  echo "round $round: $line"
  case "$line" in
    "CHECK entries=$entries lost=0 walked=$entries strays=0") ;;
    *) bad=1 ;;
  esac
done

if [ -z "${round:-}" ]; then
  echo "no round ran"
  bad=1
fi
[ "$bad" = 0 ] || echo "kept: $TOP"
exit "$bad"
