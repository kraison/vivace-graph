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

# label, expected, causes, then the rules that differ from the design's,
# as NAME=VALUE.  Also: live=1 checks ComesBack, with at most LIMIT faults
# and kills; slave=FALSE; break=SED-SCRIPT breaks the model itself, to
# see that a rule can fail.
now='PlanFirst=FALSE RoomFirst=FALSE HoldStops=FALSE UndoOrFinish=FALSE
MarkedFirst=FALSE SetTotals=FALSE SetAside="no" KeepFile=FALSE'
check() {
  local label="$1" expected="$2" causes="$3"; shift 3
  if [ "${#only[@]}" -gt 0 ]; then
    local hit='' o
    for o in "${only[@]}"; do [[ "$label" == *"$o"* ]] && hit=1; done
    [ -n "$hit" ] || return 0
  fi
  local PlanFirst=TRUE RoomFirst=TRUE HoldStops=TRUE OnFailure='"stop"' \
        UndoOrFinish=TRUE MarkedFirst=TRUE SetTotals=TRUE \
        SetAside='"disk"' KeepFile=TRUE live='' slave="${SLAVE:-TRUE}" \
        break='' set='' c r
  for r in "$@"; do local "$r"; done
  for c in $causes; do set="$set${set:+, }\"$c\""; done
  local dir="$work/$RANDOM$RANDOM"; mkdir "$dir"
  {
    [ -n "$live" ] && echo 'SPECIFICATION FairSpec' \
                   || echo 'SPECIFICATION Spec'
    cat <<CFG
CONSTANTS
  Clients = {c1, c2}
  c1 = c1
  c2 = c2
  MaxTx = $n
  Causes = {$set}
  Limit = $([ -n "$live" ] && echo "${LIMIT:-2}" || echo 0)
  Slave = $slave
  PlanFirst = $PlanFirst
  RoomFirst = $RoomFirst
  HoldStops = $HoldStops
  OnFailure = $OnFailure
  KeepFile = $KeepFile
  UndoOrFinish = $UndoOrFinish
  MarkedFirst = $MarkedFirst
  SetTotals = $SetTotals
  SetAside = $SetAside
INVARIANTS Whole SeenIsDone ErrorMeansNothing OkMeansDone SlaveWhole
  FreshIds
CFG
    [[ "$causes" == *fault* ]] || [ "$OnFailure" = '"go on"' ] ||
      echo 'INVARIANT NeverStuck'
    [ -n "$live" ] && echo 'PROPERTY ComesBack' || echo 'SYMMETRY Same'
  } > "$dir/case.cfg"
  sed "$break" "$here/Commit.tla" > "$dir/Commit.tla"
  if [ -n "$break" ] && cmp -s "$here/Commit.tla" "$dir/Commit.tla"; then
    echo "UNEXPECTED $label: nothing was broken"; failed=1; return
  fi
  (cd "$dir" && java -XX:+UseParallelGC -Xmx${HEAP:-4g} \
     -Djava.io.tmpdir="$dir" -cp "$jar" tlc2.TLC \
     -deadlock ${COVERAGE:+-coverage 1} \
     -workers "${WORKERS:-4}" -config case.cfg Commit.tla) \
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
check 'now: data'                Whole             data  $now OnFailure='"go on"'
check 'now: a time limit'        Whole             stop  $now OnFailure='"go on"'
check 'now: no room'             Whole             room  $now OnFailure='"go on"'
check 'now: a fault'             Whole             fault $now OnFailure='"go on"'
check 'now: a kill'              Whole             kill  $now OnFailure='"go on"'
check 'repaired, with an error'  ErrorMeansNothing fault $now OnFailure='"repair"' KeepFile=TRUE
check 'redone in the open store' SlaveWhole        fault OnFailure='"again"'
check 'designed: every cause'    passes            "$all"
check 'designed: no fault'       passes 'data code stop room kill'
check 'designed: it opens again' passes            "$all" live=1
check 'without the plan'         NeverStuck        data   PlanFirst=FALSE
check 'without room first'       NeverStuck        room   RoomFirst=FALSE
check 'without holding stops'    NeverStuck        stop   HoldStops=FALSE
check 'without undo or finish'   ErrorMeansNothing 'fault kill' UndoOrFinish=FALSE
check 'without keeping the file' Whole             fault  KeepFile=FALSE
check 'without marked first'     Whole             'fault kill' MarkedFirst=FALSE
check 'without set totals'       Whole             kill   SetTotals=FALSE
check 'without set aside'        ComesBack 'code kill' SetAside='"no"' live=1
check 'without a lasting mark'   Whole     'code kill' SetAside='"memory"'
# The model itself broken, one line each: every rule can fail.
check 'broken: written early'    SeenIsDone  kill \
  break='/^Name(c) ==/,/^$/{s/UNCHANGED <<places, sent/node'"'"' = cur[c] \/\\ UNCHANGED <<row, times, highest, aside, sent/}'
check 'broken: ok, and withdrawn' OkMeansDone fault \
  break='/^Withdraw(c) ==/,/^$/s/Answer(c, "error")/Answer(c, "ok")/'
check 'broken: ids from one'     FreshIds    kill \
  break="s/next' = 1 + Max({highest}.*/next' = 1/"
exit "$failed"
