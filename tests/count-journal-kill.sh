#!/usr/bin/env bash
#
# Kill a process that is committing to a store with count, unique and
# ordered indexes, and compare what the next open's indexes answer
# with a scan of its nodes (GH #521, the count journal; GH #527, a
# splice the kill interrupts), and look for every claim the writer
# committed (GH #543: a node lost from the vertex table is missing
# from the scan too).  The FiveAM tests stop a commit at
# chosen points inside one image; this is the real thing, a SIGKILL at
# a random moment.
#
# Usage:
#   tests/count-journal-kill.sh [ROUNDS]        # default 20
#
# Each round starts a writer on the same store, kills it between 0.2
# and 2.2 seconds after it begins to write, then opens the store and
# prints a CHECK line.  It exits 0 only when every round's count maps
# equal the scan's, its unique and ordered indexes agree with its
# nodes, and no committed claim is lost.  A round whose open replayed a log file (files > 0) and built
# nothing by scan (builds = 0) is one the journal settled.
#
# KJ_BACKEND=bplus-tree runs the store on the B+ tree backend, where
# a kill inside a write leaves the tree marked and the open rebuilds
# its index (GH #528): marked counts the trees an open found so.  On
# that backend the count maps are rebuilt after every replay, so no
# round is settled by the journal.
# KJ_TREE names another checkout to load graph-db from; the scratch
# store goes under ${TMPDIR:-/tmp}/graph-db-kill-journal-* and is
# removed at the end, unless a round failed: then it is kept, with the
# store as the kill left it in killed/.

set -u

ROUNDS="${1:-20}"
HERE="$(cd "$(dirname "$0")/.." && pwd -P)"
TREE="${KJ_TREE:-$HERE}"
. "$HERE/tests/env.sh"
export CL_SOURCE_REGISTRY="$(source_registry "$TREE")"
HEAP=4096
if command -v cygpath >/dev/null 2>&1; then HEAP="$TEST_HEAP"; fi

bad=0
ROOT="$(mktemp -d "${TMPDIR:-/tmp}/graph-db-kill-journal-XXXXXX")/"
trap '[ "$bad" = 0 ] && rm -rf "$ROOT"' EXIT
temp_folder "${ROOT%/}"
export KJ_ROOT="$(native_path "$ROOT")"

# exec, so that a backgrounded run's $! is SBCL itself: killing a
# subshell would leave the writer alive and writing under the checker.
run () {
  cd "$ROOT" || exit 1
  exec sbcl --core libraries.core \
       --dynamic-space-size "$HEAP" --non-interactive \
       --load "$(native_path "$HERE/tests/count-journal-kill.lisp")"
}

if ! library_image "$TREE" "$ROOT/libraries.core" > "$ROOT/image.log" 2>&1
then
  echo "the libraries could not be loaded"
  tail -20 "$ROOT/image.log"
  exit 1
fi

# The first load may compile the system; it also makes the store.
(KJ_MODE=check run) > "$ROOT/warm-up.log" 2>&1
if ! grep -q '^CHECK' "$ROOT/warm-up.log"; then
  echo "the store could not be made"
  tail -20 "$ROOT/warm-up.log"
  exit 1
fi

settled=0
for round in $(seq 1 "$ROUNDS"); do
  # Empty before the writer starts: the wait below read the last round's.
  : > "$ROOT/writer.log"
  (KJ_MODE=write run) > "$ROOT/writer.log" 2>&1 &
  writer=$!
  for _ in $(seq 1 600); do
    grep -q '^WRITING' "$ROOT/writer.log" 2>/dev/null && break
    kill -0 "$writer" 2>/dev/null || break
    sleep 0.1
  done
  if ! grep -q '^WRITING' "$ROOT/writer.log" 2>/dev/null; then
    echo "round $round: the writer did not start"
    tail -5 "$ROOT/writer.log"
    kill -9 "$writer" 2>/dev/null
    bad=1
    break
  fi
  sleep "$(awk -v r="$RANDOM" 'BEGIN { printf "%.2f", 0.2 + (r % 200) / 100 }')"
  program="$(program_of "$writer")"
  if [ "$program" != sbcl ]; then
    echo "round $round: process $writer is '$program', not the writer's SBCL"
    bad=1
    break
  fi
  kill -9 "$writer" 2>/dev/null
  wait "$writer" 2>/dev/null
  rm -rf "$ROOT/killed"
  cp -a "$ROOT/store" "$ROOT/killed"
  line="$( (KJ_MODE=check run) 2>&1 \
            | grep '^CHECK\|^MAPS\|^SCAN\|^UNIQUE\|^ORDERED\|^LOST')"
  echo "round $round: $line"
  case "$line" in
    *"equal=T indexes=T"*" lost=0"*) ;;
    *) bad=1
       echo "kept: $ROOT"
       break ;;
  esac
  case "$line" in
    "CHECK files=0 "*) ;;
    *"builds=0 marked=0 stale=NIL equal=T indexes=T"*)
      settled=$((settled + 1)) ;;
  esac
done

if [ -z "${round:-}" ]; then
  echo "no round ran"
  bad=1
fi
echo "rounds settled by the journal: $settled of $ROUNDS"
exit "$bad"
