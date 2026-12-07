#!/usr/bin/env bash
# Check SlaveCatchup.tla as the code was, is and could be.  Each case
# says what TLC must find; exits 1 when one finds anything else.
#
# Usage: TLA2TOOLS=/path/to/tla2tools.jar ./check.sh [N]
set -u
jar="${TLA2TOOLS:?set TLA2TOOLS to tla2tools.jar}"
n="${1:-3}"
here="$(cd "$(dirname "$0")" && pwd -P)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
failed=0

# label, expected, MaxDrops, AppendInOneStep, DropSecondCopy,
# SendWholeOnly, ReconnectAtEnd, ReconnectOnError; then MaxKills and
# LogRecovered, which are 0 and "no" when left out
check() {
  cat > "$work/case.cfg" <<CFG
SPECIFICATION Spec
CONSTANTS
  N = $n
  MaxDrops = $3
  AppendInOneStep = $4
  DropSecondCopy = $5
  SendWholeOnly = $6
  ReconnectAtEnd = $7
  ReconnectOnError = $8
  MaxKills = ${9:-0}
  LogRecovered = "${10:-no}"
INVARIANTS OnceInOrder NotAhead SlaveAlive
PROPERTY CaughtUp
CFG
  cp "$here/SlaveCatchup.tla" "$work/"
  (cd "$work" && java -XX:+UseParallelGC -cp "$jar" tlc2.TLC -deadlock \
     -workers 4 -config case.cfg SlaveCatchup.tla) > "$work/out" 2>&1
  local got states steps
  if grep -q 'Model checking completed. No error' "$work/out"; then
    got=passes
  elif grep -q 'Invariant .* is violated' "$work/out"; then
    got="$(sed -n 's/.*Invariant \(.*\) is violated.*/\1/p' "$work/out")"
  elif grep -q 'Temporal properties were violated' "$work/out"; then
    got=CaughtUp
  else
    got=ERROR; cat "$work/out"
  fi
  states="$(sed -n 's/.* \([0-9,]*\) distinct states found.*/\1/p' \
            "$work/out" | tail -1)"
  steps="$(grep -c '^State [0-9]*: <' "$work/out")"
  [ "$got" = "$2" ] && mark=ok || { mark=UNEXPECTED; failed=1; }
  printf '%-10s %-58s %-12s %8s states' "$mark" "$1" "$got" "$states"
  [ "$steps" -gt 0 ] && printf ', %s steps' "$((steps - 1))"
  printf '\n'
  if [ "${TRACE:-}" = "$1" ]; then grep -A400 '^State 1:' "$work/out"; fi
}

#                                                          D one  2nd whole end  err
check 'before #504, append taken as one step'  OnceInOrder 0 TRUE FALSE FALSE FALSE FALSE
check 'after #504, append taken as one step'   passes      0 TRUE TRUE FALSE FALSE FALSE
check 'at f76d66a, no dropped connection'      SlaveAlive  0 FALSE TRUE FALSE FALSE FALSE
check 'with #547, no dropped connection'       passes      0 FALSE TRUE TRUE FALSE FALSE
check 'with #547, one drop'                    SlaveAlive  1 FALSE TRUE TRUE FALSE FALSE
check 'with #547, half of #549, one drop' SlaveAlive 1 FALSE TRUE TRUE TRUE FALSE
check 'with #547 and #549, two drops'    passes     2 FALSE TRUE TRUE TRUE TRUE
check 'with #549 alone, two drops' passes     2 FALSE TRUE FALSE TRUE TRUE
check 'with #547 and #549, without #504 (control)' OnceInOrder 2 FALSE FALSE TRUE TRUE TRUE
check 'with #547 and #549, a killed master' OnceInOrder 0 FALSE TRUE TRUE TRUE TRUE 1 no
check 'logged after its file is gone, one kill' passes 0 FALSE TRUE TRUE TRUE TRUE 1 last
check 'logged after its file is gone, two kills' OnceInOrder 0 FALSE TRUE TRUE TRUE TRUE 2 last
check 'with #551, two kills' passes 0 FALSE TRUE TRUE TRUE TRUE 2 first
exit "$failed"
