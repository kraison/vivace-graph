#!/usr/bin/env bash
# Check Commit.tla: the commit as the code is, and as #10029 designs it,
# whole and with each of its rules left out.  Each case says what TLC must
# find; exits 1 when one finds anything else.
#
# Usage: TLA2TOOLS=/path/to/tla2tools.jar ./check-commit.sh [N] [CASE...]
# N transactions (3); only the cases whose label holds a CASE.  The cases
# that check that the store opens again, and the one with every level,
# have 2 whatever N is.
set -u
jar="${TLA2TOOLS:?set TLA2TOOLS to tla2tools.jar}"
n="${1:-3}"; [ $# -gt 0 ] && shift
here="$(cd "$(dirname "$0")" && pwd -P)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
failed=0

# label, expected, causes, then the rules that differ from the design's,
# as NAME=VALUE.  Also: live=1 checks the properties PROPS (all four), with
# at most LIMIT faults, kills and power losses; slave=none or device, for
# what is fed; levels, a TLA+ set; n, the transactions of this case;
# break=SED-SCRIPT breaks the model itself, to see that a rule can fail.
# A case that must fail runs with one worker: with more, which of two
# rules broken at one depth TLC names changes from run to run.
# What is built today, with the log in place of the files (#10077):
# without #10044, #10045 and #10046.
built='RoomFirst=FALSE SetAside="no"'; goon='"go on"'
check() {
  local label="$1" expected="$2" causes="$3"; shift 3
  if [ "${#only[@]}" -gt 0 ]; then
    local hit='' o
    for o in "${only[@]}"; do [[ "$label" == *"$o"* ]] && hit=1; done
    [ -n "$hit" ] || return 0
  fi
  local PlanFirst=TRUE RoomFirst=TRUE HoldStops=TRUE OnFailure='"stop"' \
        SetTotals=TRUE SetAside='"disk"' UndoFails='"unsure"' \
        SealUndo=TRUE FlushTo='"appended"' FlushAtOpen=TRUE \
        SlaveStops=TRUE PullFlush=TRUE AckFlush=TRUE \
        Memory=FALSE ReplayFrom='"image"' SealImage=TRUE \
        RetireBy='"image"' PastImage=TRUE ImageAside=TRUE \
        RetireFed='"has"' Behind='"refused"' NoteFirst=TRUE NoteKept=TRUE \
        DiskCkpt=FALSE KeepAbove=TRUE CountChecked=TRUE \
        levels="${LEVELS:-{\"flushed\"\}}" live='' \
        props='ComesBack Returns CaughtUp Answered' \
        slave="${SLAVE:-slave}" n="$n" break='' set='' c r
  for r in "$@"; do local "$r"; done
  for c in $causes; do set="$set${set:+, }\"$c\""; done
  local dir="$work/$RANDOM$RANDOM" workers="${WORKERS:-4}"; mkdir "$dir"
  [ "$expected" = passes ] || workers=1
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
  Slave = "$slave"
  PlanFirst = $PlanFirst
  RoomFirst = $RoomFirst
  HoldStops = $HoldStops
  Levels = $levels
  OnFailure = $OnFailure
  SetTotals = $SetTotals
  SetAside = $SetAside
  UndoFails = $UndoFails
  SealUndo = $SealUndo
  FlushTo = $FlushTo
  FlushAtOpen = $FlushAtOpen
  SlaveStops = $SlaveStops
  PullFlush = $PullFlush
  AckFlush = $AckFlush
  Memory = $Memory
  ReplayFrom = $ReplayFrom
  SealImage = $SealImage
  RetireBy = $RetireBy
  PastImage = $PastImage
  ImageAside = $ImageAside
  RetireFed = $RetireFed
  Behind = $Behind
  NoteFirst = $NoteFirst
  NoteKept = $NoteKept
  DiskCkpt = $DiskCkpt
  KeepAbove = $KeepAbove
  CountChecked = $CountChecked
INVARIANTS Whole LogWhole SeenIsDone StrictUnseen ErrorMeansNothing
  OkMeansDone RefusedStaysOut Durable NoGaps NotSent SlaveWhole
  SlaveLogWhole FreshIds NotLeftBehind Reaches NothingUndone
CFG
    [[ "$causes" == *fault* || "$causes" == *log* ]] ||
      echo 'INVARIANTS NeverStuck AlwaysSure'
    [ -n "$live" ] && echo "PROPERTIES $props" ||
      echo 'SYMMETRY Same'
  } > "$dir/case.cfg"
  sed "$break" "$here/Commit.tla" > "$dir/Commit.tla"
  if [ -n "$break" ] && cmp -s "$here/Commit.tla" "$dir/Commit.tla"; then
    echo "UNEXPECTED $label: nothing was broken"; failed=1; return
  fi
  (cd "$dir" && java -XX:+UseParallelGC -Xmx${HEAP:-4g} \
     -Djava.io.tmpdir="$dir" -cp "$jar" tlc2.TLC \
     -deadlock ${COVERAGE:+-coverage 1} \
     -workers "$workers" -config case.cfg Commit.tla) \
     > "$dir/out" 2>&1
  local got states steps mark
  if grep -q 'Model checking completed. No error' "$dir/out"; then
    got=passes
  elif grep -q 'Invariant .* is violated' "$dir/out"; then
    got="$(sed -n 's/.*Invariant \(.*\) is violated.*/\1/p' "$dir/out")"
  elif grep -q 'Temporal properties were violated' "$dir/out"; then
    case "$props" in
      *' '*) got="$(grep -q 'Returns' "$dir/out" && echo Returns ||
                    echo ComesBack)" ;;
      *) got="$props" ;;
    esac
  else
    got=ERROR; cat "$dir/out"
  fi
  states="$(sed -n 's/.* \([0-9,]*\) distinct states found.*/\1/p' \
            "$dir/out" | tail -1)"
  steps="$(grep -c '^State [0-9]*: <' "$dir/out")"
  [ "$got" = "$expected" ] && mark=ok || { mark=UNEXPECTED; failed=1; }
  printf '%-10s %-46s %-17s %11s states' "$mark" "$label" "$got" "$states"
  [ "$steps" -gt 0 ] && printf ', %s steps' "$((steps - 1))"
  printf '\n'
  if [ -n "${TRACE:-}" ]; then grep -A3000 '^State 1:' "$dir/out"; fi
  # Each action, how many new states it found and how often it was taken.
  if [ -n "${COVERAGE:-}" ]; then
    grep -E '^<[A-Za-z]+ line' "$dir/out" | sort -u; fi
}
only=("$@")

all='data code stop room fault log kill power'
every='{"strict", "flushed", "relaxed"}'
check 'built: the log under the commit of today' passes \
  'data stop log kill power' $built OnFailure="$goon"
check 'built: no room'           Whole     room  $built OnFailure="$goon"
check 'built: a fault'           Whole     fault $built OnFailure="$goon"
check 'built: other code at the open' ComesBack 'code kill' $built \
  OnFailure="$goon" live=1 n=2
check 'designed: every cause'    passes    "$all"
# Three long ones with a log that lets go of nothing, as before #10080:
# 'every level' has the levels with one that does.
kept='RetireFed="no"'
check 'designed: no fault'       passes    'data code stop room kill power' \
  $kept
check 'designed: strict'         passes    "$all" levels='{"strict"}' $kept
check 'designed: relaxed'        passes    "$all" levels='{"relaxed"}' $kept
check 'designed: every level'    passes    "$all" levels="$every" n=2
check 'designed: it opens again' passes    "$all" live=1 n=2
check 'designed: a device'       passes    "$all" slave=device
check 'designed: a device, every level' passes "$all" slave=device \
  levels="$every" n=2
check 'designed: a pull is answered' passes "$all" slave=device live=1 n=2
check 'repaired, with an error'  ErrorMeansNothing fault OnFailure='"repair"'
check 'redone in the open store' passes    fault OnFailure='"again"'
check 'without the plan'         NeverStuck data PlanFirst=FALSE
check 'without room first'       NeverStuck room RoomFirst=FALSE
check 'without holding stops'    NeverStuck stop HoldStops=FALSE
check 'without set totals'       Whole     kill  SetTotals=FALSE
check 'without set aside'        ComesBack 'code kill' SetAside='"no"' live=1 \
  n=2
check 'without a lasting mark'   Whole     'code kill' SetAside='"memory"'
check 'a cut that fails: an error, and on' LogWhole 'log kill' \
  UndoFails="$goon"
check 'a cut that fails: a commit' OkMeansDone log UndoFails='"ok"'
check 'without flushing a cut'   RefusedStaysOut 'log power' SealUndo=FALSE
check 'a flush counts what was written' RefusedStaysOut log FlushTo='"written"'
check 'a flush counts what is appended at its end' NotSent '' \
  FlushTo='"ended"'
check 'without a flush at the open' NotSent kill FlushAtOpen=FALSE
check 'a slave that goes on after a failed apply' SlaveWhole fault \
  SlaveStops=FALSE
check 'a pull answered before its flush' NotSent '' slave=device \
  PullFlush=FALSE
check 'an op taken, and told before its flush' NotSent '' slave=device \
  AckFlush=FALSE levels='{"relaxed"}'
# A memory graph (#10079): its places are its image's and the log's.
mem='Memory=TRUE slave=none'
check 'memory: every cause'      passes    "$all" $mem
check 'memory: every level'      passes    "$all" $mem levels="$every" n=2
check 'memory: it opens again'   passes    "$all" $mem live=1 n=2
check 'memory: beside a slave'   passes    "$all" Memory=TRUE n=2
check 'memory: beside a device'  passes    "$all" Memory=TRUE slave=device n=2
check 'memory: replayed above the mark' Whole kill $mem \
  ReplayFrom='"mark"'
check 'memory: an image before the flush' LogWhole power $mem \
  SealImage=FALSE
check 'memory: retired by what is applied' Durable kill $mem \
  RetireBy='"applied"'
check 'memory: a mark left below the image' Whole power $mem \
  PastImage=FALSE
check 'memory: a mark left below the image, and its ids' FreshIds power \
  $mem PastImage=FALSE \
  break='s/IF Memory THEN highest >= Max(done) ELSE/IF Memory THEN TRUE ELSE/'
check 'memory: an image that forgets a view set aside' Whole \
  'code kill' $mem ImageAside=FALSE
# Retiring a log that feeds (#10080).
check 'retire: a log that feeds keeps all' passes "$all" RetireFed='"no"'
check 'retire: by what is applied' NotLeftBehind '' RetireFed='"applied"'
check 'retire: by what was sent' NotLeftBehind kill RetireFed='"sent"'
check 'retire: a slave that is behind is fed' SlaveLogWhole '' Behind='"fed"'
check 'retire: the note after the cut' SlaveLogWhole '' NoteFirst=FALSE
check 'retire: a note that an open forgets' SlaveLogWhole kill NoteKept=FALSE
# The model itself broken, one line each: every rule can fail.
check 'broken: the mark first'   Whole       kill \
  break='/^Write(i, t) ==/,/^$/{s/IF i = 1 THEN t ELSE node/IF i = 4 THEN t ELSE node/;s/IF i = 4 \/\\ t > highest/IF i = 1 \/\\ t > highest/}'
check 'broken: written early'    SeenIsDone  log \
  break='/^RecordFails(c) ==/,/^$/{s/UNCHANGED <<places, disk/node'"'"' = cur[c] \/\\ UNCHANGED <<row, times, highest, aside, disk/}'
check 'broken: ok, and cut off'  OkMeansDone log \
  break='/^Seal(c) ==/,/^$/s/Tell({c}, "error")/Tell({c}, "ok")/'
check 'broken: ids from one'     FreshIds    kill \
  break="s/next' = 1 + Max({highest}.*/next' = 1/"
check 'broken: back before its flush' Durable '' \
  break='/^Return(c) ==/,/^$/s/ \/\\ Flushed(cur\[c\])//'
check 'broken: sent before it is flushed' NotSent '' \
  break='/^Feed ==/,/^$/s/i <= flushed \/\\ log\[i\] > sent/log[i] > sent/'
check 'broken: a strict commit applied first' StrictUnseen '' \
  levels='{"strict"}' \
  break='/^Record(c) ==/,/^$/s/IF lvl\[cur\[c\]\] = "strict"/IF FALSE/'
check 'broken: opened as usual after a kill in doubt' Whole 'log kill' \
  break='s/End("halted") \/\\ UNCHANGED disk/End("dead") \/\\ UNCHANGED disk/'
check 'broken: a slave that applies what it has not logged' \
  SlaveLogWhole '' \
  break='/^Take ==/,/^$/s/slog'"'"' = Append(slog, Head(mail))/slog'"'"' = slog/'
check 'broken: a slave that connects once' CaughtUp kill live=1 n=2 \
  props=CaughtUp \
  break='/^Connect ==/,/^$/s/sst = "up" \/\\ sat = 0/& \/\\ top = 0/'
check 'broken: a pull that waits for a flush nobody makes' Answered '' \
  slave=device live=1 n=2 props=Answered levels='{"relaxed"}' \
  break='/^FlushStart ==/,/^$/s/snap = <<>>$/& \/\\ Waiting # {}/'
# A pull's frontier may be the mark alone, which no record stands behind.
check 'broken: a mark that a power loss takes back' NotSent "$all" \
  Memory=TRUE slave=device n=2 \
  break='s/h \\in low\.\.highest/h \\in 0..highest/'
# A store on disk with checkpoints, restored after a power loss (#10120).
ckpt='DiskCkpt=TRUE slave=none'
check 'checkpoint: a store on disk' passes 'data stop kill power' $ckpt
check 'checkpoint: every cause'  passes    "$all" $ckpt n=2
check 'checkpoint: it opens again' passes  'kill power' $ckpt live=1 n=2 \
  props='ComesBack Returns'
check 'checkpoint: beside a slave' passes  'kill power' DiskCkpt=TRUE n=2
check 'checkpoint: a log that goes below it' Reaches 'kill power' $ckpt \
  KeepAbove=FALSE n=2
check 'checkpoint: a restore that skips the count' NothingUndone \
  'kill power' $ckpt CountChecked=FALSE n=2
# Without the two rules that stop it, such a restore loses a commit.
check 'broken: a restore from where the log does not reach' Durable \
  'kill power' $ckpt KeepAbove=FALSE n=2 \
  break='s/^CanRestore == \/\\ base <= img.pos$/CanRestore == \/\\ TRUE/;s/^Reaches == .*$/Reaches == TRUE/'
exit "$failed"
