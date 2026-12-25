#!/usr/bin/env bash
#
# Run one end of a replication run on another host (#10011).
#
# Usage: a runner's REPL_MASTER_LISP_CMD, REPL_SLAVE_LISP_CMD,
# REPL_HUB_LISP_CMD or REPL_DEVICE_LISP_CMD, called as "on-host.sh FILE".
# tests/replication-runs.sh sets all of this.
#
#   ON_HOST       where: what ssh takes, with a key that needs no password
#   ON_HOST_TREE  the same commit's checkout there
#   ON_HOST_DIR   a folder there; the run gets one of its own in it
#
# Loads the same FILE of ON_HOST_TREE there, in SBCL, with the REPL_
# settings, whose paths it translates.  The two ends wait for each other
# by flag files, which have no dot in their names: it copies those both
# ways as they appear.  Exits as the Lisp there did.
#
# One ssh connection carries all of it: the flags on stdin and stdout, the
# Lisp's output on stderr.  When it breaks, the Lisp there is stopped.

set -u
: "${ON_HOST:?}" "${ON_HOST_TREE:?}" "${ON_HOST_DIR:?}" "${REPL_WORK:?}"
ROOT="$(cd "$(dirname "$0")/.." && pwd -P)"
FILE="$(cd "$(dirname "$1")" && pwd -P)/$(basename "$1")"
FILE="${FILE#"$ROOT"/}"
THERE="$ON_HOST_DIR/$(basename "$REPL_WORK")"
ENDED="$REPL_WORK/on-host.$$.ended"

seen=" "
new_flags() { # the names of the flag files in the folder $1, each once
  local file
  for file in "$1"/*; do
    file="${file##*/}"
    case "$file" in *.* | "*") continue ;; esac
    [ -f "$1/$file" ] || continue
    case "$seen" in *" $file "*) continue ;; esac
    seen="$seen$file "
    printf '%s\n' "$file"
  done
}

take_flags() { # make those named on stdin in the folder $1
  local file
  while IFS= read -r file; do
    [ -e "$1/$file" ] || : >"$1/$file"
  done
}

there() { # on the other host: TREE FOLDER FILE
  local lisp reader code
  cd "$1" && . tests/env.sh && mkdir -p "$2" || return 1
  export CL_SOURCE_REGISTRY="$(source_registry "$PWD")"
  # The runner made these folders at its end only.
  mkdir -p "$2/master" "$2/slave" "$2/hub" "$2/device" "$2/dev-a" "$2/dev-b"
  exec 3<&0
  sbcl --dynamic-space-size "$TEST_HEAP" --non-interactive --load "$3" \
    </dev/null >&2 3<&- &
  lisp=$!
  { take_flags "$2" <&3; kill "$lisp"; } >/dev/null 2>&1 &
  reader=$!
  while kill -0 "$lisp" 2>/dev/null; do
    new_flags "$2"
    sleep 0.2
  done
  new_flags "$2"
  wait "$lisp"
  code=$?
  kill "$reader"
  return "$code"
}

settings() {
  env | grep '^REPL_[A-Z_]*=' | grep -v '_LISP_CMD=' |
    while IFS= read -r line; do
      printf 'export %q\n' "${line//"$REPL_WORK"/$THERE}"
    done
}

{
  declare -f new_flags take_flags there
  settings
  printf 'seen=" "; there %q %q %q; exit\n' "$ON_HOST_TREE" "$THERE" "$FILE"
  while [ -d "$REPL_WORK" ] && ! [ -e "$ENDED" ]; do
    new_flags "$REPL_WORK"
    sleep 0.2
  done
} | {
  ssh -o BatchMode=yes -o ConnectTimeout=15 -o ServerAliveInterval=15 \
    "$ON_HOST" bash -s
  echo $? >"$ENDED"
} | take_flags "$REPL_WORK"
exit "$(cat "$ENDED")"
