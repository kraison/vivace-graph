#!/usr/bin/env bash
# Check TriedLock.tla: the lock as #10063 designs it, and with each of its
# rules left out.  Each case says what TLC must find; exits 1 when one
# finds anything else.
#
# Usage: TLA2TOOLS=/path/to/tla2tools.jar ./check-tried-lock.sh [CASE...]
# Only the cases whose label holds a CASE; all of them with none.
set -u
jar="${TLA2TOOLS:?set TLA2TOOLS to tla2tools.jar}"
here="$(cd "$(dirname "$0")" && pwd -P)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
only=("$@")
failed=0

# label, expected, then what differs from the design, as NAME=VALUE.
# expected: holds, deadlock, liveness, or the invariant that must break
# (a lost wake breaks NoLostWake before TLC sees the deadlock).
# check=live looks for EveryoneGetsIt and not for the invariants.
check() {
  local label="$1" expected="$2"; shift 2
  if [ "${#only[@]}" -gt 0 ]; then
    local hit='' o
    for o in "${only[@]}"; do [[ "$label" == *"$o"* ]] && hit=1; done
    [ -n "$hit" ] || return 0
  fi
  local Leavers='{}' MayStop=TRUE Reserve=TRUE LookAfterTake=TRUE \
        LookBeforeTake=TRUE \
        JoinThenTry=TRUE LeaverDropsReservation=TRUE \
        LeaverPassesWake=TRUE LeaverAlwaysWakes=TRUE Patience=2 \
        Stoppers='{}' Resume=TRUE Lapse=TRUE LapseAnyone=FALSE \
        WakeTheReserved=TRUE \
        check='' r
  for r in "$@"; do local "$r"; done
  local dir="$work/$RANDOM$RANDOM"; mkdir "$dir"
  cp "$here/TriedLock.tla" "$dir/"
  {
    echo 'SPECIFICATION Spec'
    cat <<CFG
CONSTANTS
  Threads = {t1, t2, t3}
  None = None
  Patience = $Patience
  Leavers = $Leavers
  MayStop = $MayStop
  Reserve = $Reserve
  LookBeforeTake = $LookBeforeTake
  LookAfterTake = $LookAfterTake
  JoinThenTry = $JoinThenTry
  LeaverDropsReservation = $LeaverDropsReservation
  LeaverPassesWake = $LeaverPassesWake
  LeaverAlwaysWakes = $LeaverAlwaysWakes
  Stoppers = $Stoppers
  Resume = $Resume
  Lapse = $Lapse
  LapseAnyone = $LapseAnyone
  WakeTheReserved = $WakeTheReserved
CFG
    if [ "$check" = live ]; then
      echo 'PROPERTY EveryoneGetsIt'
      echo 'CHECK_DEADLOCK FALSE'
    elif [ "$Leavers$Stoppers$LapseAnyone" != '{}{}FALSE' ]; then
      echo 'INVARIANTS OneHolder ReservedIsQueued OnlyTheReserved' \
           'LapsedIsQueued NoLostWake'
    else
      echo 'INVARIANTS OneHolder ReservedIsQueued OnlyTheReserved' \
           'LapsedIsQueued NoLostWake Bounded'
    fi
  } > "$dir/TriedLock.cfg"
  local out found
  out="$(cd "$dir" && java -XX:+UseParallelGC -cp "$jar" tlc2.TLC \
          -workers auto -config TriedLock.cfg TriedLock.tla 2>&1)"
  if grep -q 'No error has been found' <<<"$out"; then found=holds
  elif grep -q 'Deadlock reached' <<<"$out"; then found=deadlock
  elif grep -q 'Temporal properties were violated' <<<"$out"; then
    found=liveness
  else
    found="$(sed -n 's/^Error: Invariant \([A-Za-z]*\) is violated.*/\1/p' \
              <<<"$out" | head -1)"
    [ -n "$found" ] || found="$(grep -m1 '^Error' <<<"$out")"
  fi
  local states
  states="$(sed -n 's/^\([0-9]*\) states generated, \([0-9]*\) distinct.*/\2/p' \
            <<<"$out" | tail -1)"
  if [ "$found" = "$expected" ]; then
    printf 'ok    %-52s %s (%s states)\n' "$label" "$found" "${states:-?}"
  else
    printf 'WRONG %-52s %s, expected %s\n' "$label" "$found" "$expected"
    failed=1
    [ -n "${TRACE:-}" ] && printf '%s\n' "$out"
  fi
}

some='Leavers={t2,t3}'
check 'the design, nobody leaves'              holds
check 'the design, two of three may leave'     holds    "$some"
check 'the design: a sleeper gets the lock'    holds    check=live MayStop=FALSE
check 'the design: one beside two that leave'  holds    check=live \
      MayStop=FALSE "$some"
check 'no reservation: passed without bound'   Bounded  Reserve=FALSE
check 'no reservation: a sleeper starves'      liveness check=live \
      MayStop=FALSE Reserve=FALSE
check 'no look before the take: kept out'      liveness check=live \
      MayStop=FALSE "$some" LookBeforeTake=FALSE
check 'no look after the take'       OnlyTheReserved    LookAfterTake=FALSE
check 'a sleeper that does not try again'    NoLostWake JoinThenTry=FALSE
check 'a leaver keeps its reservation' ReservedIsQueued "$some" \
      LeaverDropsReservation=FALSE
check 'a leaver swallows its wake'           NoLostWake "$some" \
      LeaverPassesWake=FALSE
check 'a leaver wakes only when it was woken' NoLostWake "$some" \
      LeaverAlwaysWakes=FALSE
# A thread that stops while it waits, and the reservation that lapses.
stops='Stoppers={t3}'
check 'the design, one may stop for a while'   holds    "$stops"
check 'the design, one stops, one may leave'   holds    "$stops" \
      'Leavers={t2}'
check 'the design: two beside one stopped for good' holds check=live \
      MayStop=FALSE "$stops" Resume=FALSE
check 'no lapse: one stopped holds up the rest' liveness check=live \
      MayStop=FALSE "$stops" Resume=FALSE Lapse=FALSE
check 'a slow thread lapses too: no rule breaks' holds  LapseAnyone=TRUE
check 'a slow thread that lapses every time'   liveness check=live \
      MayStop=FALSE LapseAnyone=TRUE
check 'a release wakes the oldest, not the kept' NoLostWake \
      LapseAnyone=TRUE WakeTheReserved=FALSE
exit $failed
