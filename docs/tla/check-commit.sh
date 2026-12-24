#!/usr/bin/env bash
# Check Commit.tla: the commit as the code is, and as #10029 designs it,
# whole and with each of its rules left out.  Each case says what TLC must
# find; exits 1 when one finds anything else.
#
# Usage: TLA2TOOLS=/path/to/tla2tools.jar ./check-commit.sh [N] [CASE...]
# N transactions (3); only the cases whose label holds a CASE.
set -u
jar="${TLA2TOOLS:?set TLA2TOOLS to tla2tools.jar}"
n="${1:-3}"; [ $# -gt 0 ] && shift
here="$(cd "$(dirname "$0")" && pwd -P)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
failed=0

# label, expected, causes, rules: PlanFirst RoomFirst HoldStops OnFailure
# UndoOrFinish MarkedFirst SetTotals SetAside.  "live" as the last word
# checks ComesBack too, with at most LIMIT faults and kills.
check() {
  local label="$1" expected="$2" causes="$3"; shift 3
  if [ "${#only[@]}" -gt 0 ]; then
    local hit='' o
    for o in "${only[@]}"; do [[ "$label" == *"$o"* ]] && hit=1; done
    [ -n "$hit" ] || return 0
  fi
  local set='' c
  for c in $causes; do set="$set${set:+, }\"$c\""; done
  local dir="$work/$RANDOM$RANDOM"; mkdir "$dir"
  {
    [ "${9:-}" = live ] && echo 'SPECIFICATION FairSpec' \
                        || echo 'SPECIFICATION Spec'
    cat <<CFG
CONSTANTS
  Clients = {c1, c2}
  c1 = c1
  c2 = c2
  MaxTx = $n
  Causes = {$set}
  Limit = $([ "${9:-}" = live ] && echo "${LIMIT:-2}" || echo 0)
  PlanFirst = $1
  RoomFirst = $2
  HoldStops = $3
  OnFailure = "$4"
  UndoOrFinish = $5
  MarkedFirst = $6
  SetTotals = $7
  SetAside = $8
INVARIANTS Whole SeenIsDone ErrorMeansNothing OkMeansDone SlaveAgrees
  FreshIds
CFG
    [[ "$causes" == *fault* ]] || [ "$4" = 'go on' ] ||
      echo 'INVARIANT NeverStuck'
    [ "${9:-}" = live ] && echo 'PROPERTY ComesBack' || echo 'SYMMETRY Same'
  } > "$dir/case.cfg"
  cp "$here/Commit.tla" "$dir/"
  (cd "$dir" && java -XX:+UseParallelGC -Xmx${HEAP:-4g} \
     -Djava.io.tmpdir="$dir" -cp "$jar" tlc2.TLC \
     -deadlock ${COVERAGE:+-coverage 1} -workers "${WORKERS:-4}" -config case.cfg Commit.tla) \
     > "$dir/out" 2>&1
  local got states steps mark
  if grep -q 'Model checking completed. No error' "$dir/out"; then
    got=passes
  elif grep -q 'Invariant .* is violated' "$dir/out"; then
    got="$(sed -n 's/.*Invariant \(.*\) is violated.*/\1/p' "$dir/out")"
  elif grep -q 'Temporal properties were violated' "$dir/out"; then
    got=ComesBack
  else
    got=ERROR; cat "$dir/out"
  fi
  states="$(sed -n 's/.* \([0-9,]*\) distinct states found.*/\1/p' \
            "$dir/out" | tail -1)"
  steps="$(grep -c '^State [0-9]*: <' "$dir/out")"
  [ "$got" = "$expected" ] && mark=ok || { mark=UNEXPECTED; failed=1; }
  printf '%-10s %-50s %-18s %11s states' "$mark" "$label" "$got" "$states"
  [ "$steps" -gt 0 ] && printf ', %s steps' "$((steps - 1))"
  printf '\n'
  if [ -n "${TRACE:-}" ]; then grep -A600 '^State 1:' "$dir/out"; fi
  # Each action, how many new states it found and how often it was taken.
  if [ -n "${COVERAGE:-}" ]; then
    grep -E '^<[A-Za-z]+ line' "$dir/out" | sort -u; fi
}
only=("$@")

all='data code stop room fault kill'
#                                                   plan  room  hold  failure  undo  older total aside
check 'now: data'                 Whole             'data'       FALSE FALSE FALSE 'go on' FALSE FALSE FALSE FALSE
check 'now: a time limit'         Whole             'stop'       FALSE FALSE FALSE 'go on' FALSE FALSE FALSE FALSE
check 'now: no room'              Whole             'room'       FALSE FALSE FALSE 'go on' FALSE FALSE FALSE FALSE
check 'now: a kill'               Whole             'kill'       FALSE FALSE FALSE 'go on' FALSE FALSE FALSE FALSE
check 'repair, with an error'     ErrorMeansNothing 'fault'      FALSE FALSE FALSE repair  FALSE FALSE TRUE  FALSE
check 'designed: every cause'     passes            "$all"       TRUE  TRUE  TRUE  finish  TRUE  TRUE  TRUE  TRUE
check 'designed: no fault'        passes 'data code stop room kill' TRUE TRUE TRUE finish  TRUE  TRUE  TRUE  TRUE
check 'designed: it opens again'  passes            "$all"       TRUE  TRUE  TRUE  finish  TRUE  TRUE  TRUE  TRUE live
check 'without the plan'          NeverStuck        'data'       FALSE TRUE  TRUE  finish  TRUE  TRUE  TRUE  TRUE
check 'without room first'        NeverStuck        'room'       TRUE  FALSE TRUE  finish  TRUE  TRUE  TRUE  TRUE
check 'without holding stops'     NeverStuck        'stop'       TRUE  TRUE  FALSE finish  TRUE  TRUE  TRUE  TRUE
check 'without undo or finish'    ErrorMeansNothing 'fault kill' TRUE  TRUE  TRUE  finish  FALSE TRUE  TRUE  TRUE
check 'without marked first'      Whole             'fault kill' TRUE  TRUE  TRUE  finish  TRUE  FALSE TRUE  TRUE
check 'without set totals'        Whole             'kill'       TRUE  TRUE  TRUE  finish  TRUE  TRUE  FALSE TRUE
check 'without set aside'         ComesBack         'code kill'  TRUE  TRUE  TRUE  finish  TRUE  TRUE  TRUE  FALSE live
exit "$failed"
