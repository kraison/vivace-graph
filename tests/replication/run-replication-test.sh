#!/usr/bin/env bash
#
# Two-process master/slave replication test for VivaceGraph.
#
# Replication CANNOT be tested with master and slave in one Lisp image: they
# would share the process-global *buffer-pool*, the *graphs* registry and other
# global state, which produces false failures (e.g. apparent double-applies).
# This harness runs the master and the slave as TWO SEPARATE OS processes
# talking over a loopback socket -- the only faithful setup.
#
# Usage:
#   tests/replication/run-replication-test.sh
#
# Environment overrides:
#   REPL_LISP_CMD   how to load+run a Lisp file (default: "sbcl --non-interactive --load")
#                   e.g. for ECL:  REPL_LISP_CMD="ecl --load"
#                        for CCL:  REPL_LISP_CMD="ccl --load"
#   REPL_MASTER_LISP_CMD, REPL_SLAVE_LISP_CMD
#                   the same for one end (default: REPL_LISP_CMD)
#   REPL_MASTER_HOST  where the slave connects (default: localhost)
#   REPL_PORT       TCP port for the master listener (default: random high port)
#
# tests/replication-runs.sh runs it with an end on another host.
#
# Exits 0 if the slave converges to the master's state on every check, else 1.

set -u
HERE="$(cd "$(dirname "$0")" && pwd -P)"
. "$HERE/../env.sh"
# This checkout, not one that Quicklisp knows.
export CL_SOURCE_REGISTRY="$(source_registry "$(cd "$HERE/../.." && pwd -P)")"
SBCL="sbcl --dynamic-space-size $TEST_HEAP --non-interactive --load"
LISP_CMD="${REPL_LISP_CMD:-$SBCL}"
MASTER_LISP_CMD="${REPL_MASTER_LISP_CMD:-$LISP_CMD}"
SLAVE_LISP_CMD="${REPL_SLAVE_LISP_CMD:-$LISP_CMD}"
PORT="${REPL_PORT:-$(( 17000 + RANDOM % 2000 ))}"
WORK="$(mktemp -d "${TMPDIR:-/tmp}/vg-repl-XXXXXX")"

export REPL_WORK="$WORK"
export REPL_MASTER_DIR="$WORK/master/"
export REPL_SLAVE_DIR="$WORK/slave/"
export REPL_PORT="$PORT"
mkdir -p "$REPL_MASTER_DIR" "$REPL_SLAVE_DIR"

echo "Replication test: master='$MASTER_LISP_CMD' slave='$SLAVE_LISP_CMD' port=$PORT work=$WORK"

# Master runs in the background; it commits TX1, waits for the slave to connect,
# then streams TX2/TX3 live, closes and reopens, and ends itself with status 9
# inside a commit.  A second one recovers and exits when the slave signals done.
{
  $MASTER_LISP_CMD "$HERE/master.lisp"
  code=$?
  if [ "$code" -eq 9 ]; then
    REPL_MASTER_RECOVER=1 $MASTER_LISP_CMD "$HERE/master.lisp"
    code=$?
  fi
  exit "$code"
} > "$WORK/master.out" 2>&1 &
MPID=$!

# Slave runs in the foreground; it waits for the master's "ready" flag itself.
$SLAVE_LISP_CMD "$HERE/slave.lisp" > "$WORK/slave.out" 2>&1
SLAVE_CODE=$?

wait "$MPID" 2>/dev/null
MASTER_CODE=$?
kill "$MPID" 2>/dev/null   # belt and suspenders

echo "--- master output ---"
grep -E 'MASTER' "$WORK/master.out" 2>/dev/null || cat "$WORK/master.out"
echo "--- slave output ---"
grep -E '  ok|  FAIL|SLAVE|ERROR' "$WORK/slave.out" 2>/dev/null || cat "$WORK/slave.out"

if [ "$SLAVE_CODE" -eq 0 ]; then
  echo "RESULT: PASS"
  rm -rf "$WORK"
  exit 0
else
  echo "RESULT: FAIL (slave exit $SLAVE_CODE, master exit $MASTER_CODE)"
  echo "logs kept in: $WORK"
  exit 1
fi
