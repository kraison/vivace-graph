#!/usr/bin/env bash
# Drive the GUI's page in a headless browser (GH #580, unit 2 task 1).
#   tests/gui/run-page-drive.sh [SHOT-DIR]
# Exits 0 when every check passed, 1 when one failed, the page logged
# an error, SBCL died or READY never came, and 2 when node, SBCL, the
# browser or the other host is missing (it says which).  Every wait has
# a time limit; on exit SBCL and the browser are stopped and the scratch
# is removed.
#
#   CHROME        the browser, where it runs
#   ON_HOST       run node and the browser on this host, which ssh takes
#                 with a key that needs no password; the server runs here
#   ON_HOST_TREE  the same commit's checkout there
#   DRIVE_AT      "PORT PORT": a server that is running already, at / and
#                 at /gui/, on 127.0.0.1; none is started or stopped

set -u

here="$(cd "$(dirname "$0")" && pwd -P)"
root="$(cd "$here/../.." && pwd -P)"
. "$root/tests/env.sh"

missing () {
  echo "missing $1" >&2
  exit 2
}
need () {
  command -v "$1" > /dev/null 2>&1 || missing "$1: $2"
}

on_host () {
  ssh -o BatchMode=yes -o ConnectTimeout=15 -o ServerAliveInterval=15 \
    "$@"
}

if [ -n "${DRIVE_AT:-}" ]; then
  [[ "$DRIVE_AT" =~ ^[0-9]+\ [0-9]+$ ]] ||
    missing "server: DRIVE_AT is \"$DRIVE_AT\", not \"PORT PORT\""
else
  need sbcl "SBCL is required"
fi

chrome="${CHROME:-}"
headless=""
if [ -n "${ON_HOST:-}" ]; then
  need ssh "it reaches ON_HOST"
  [ -n "${ON_HOST_TREE:-}" ] || missing "tree on $ON_HOST: set ON_HOST_TREE"
  on_host "$ON_HOST" \
    "test -x $(printf %q "$ON_HOST_TREE/tests/gui/run-page-drive.sh")"
  case $? in
    0) ;;
    255) missing "host: no answer from $ON_HOST" ;;
    *) missing "tree on $ON_HOST: no run-page-drive.sh in $ON_HOST_TREE" ;;
  esac
else
  need node "node 22 is required"
  if [ -z "$chrome" ]; then
    for candidate in \
      "$HOME"/.cache/ms-playwright/chromium_headless_shell-*/\
chrome-headless-shell-linux64/chrome-headless-shell; do
      [ -x "$candidate" ] && chrome="$candidate"
    done
  fi
  # On Windows, the browser that is installed.
  if [ -z "$chrome" ] && command -v cygpath > /dev/null 2>&1; then
    for candidate in \
      "${PROGRAMFILES:-}/Google/Chrome/Application/chrome.exe" \
      "$(printenv 'ProgramFiles(x86)')/Microsoft/Edge/Application/\
msedge.exe"; do
      [ -z "$chrome" ] && [ -x "$candidate" ] && chrome="$candidate"
    done
  fi
  if [ -z "$chrome" ] || [ ! -x "$chrome" ]; then
    missing "browser: no Chromium headless shell; set CHROME"
  fi
  # A whole browser opens a window unless told not to.
  case "$chrome" in
    *headless*) ;;
    *) headless="--headless" ;;
  esac
fi

work="$(mktemp -d "${TMPDIR:-/tmp}/graph-db-gui-page-XXXXXX")" || exit 1
shots="${1:-$work/shots}"
mkdir -p "$shots" "$work/chrome"
: > "$work/sbcl.log"
: > "$work/chrome.log"

sbcl_pid=""
browser_pid=""
driver_pid=""
fd_open=0

stop () {
  local pid="$1"
  kill "$pid" 2> /dev/null
  for _ in $(seq 1 30); do
    kill -0 "$pid" 2> /dev/null || break
    sleep 0.1
  done
  kill -9 "$pid" 2> /dev/null
  wait "$pid" 2> /dev/null
}

cleanup () {
  if [ -n "$driver_pid" ]; then
    stop "$driver_pid"
    driver_pid=""
  fi
  if [ -n "$browser_pid" ]; then
    stop "$browser_pid"
    browser_pid=""
  fi
  if [ "$fd_open" = 1 ]; then
    exec 3>&-
    fd_open=0
  fi
  if [ -n "$sbcl_pid" ]; then
    for _ in $(seq 1 50); do
      kill -0 "$sbcl_pid" 2> /dev/null || break
      sleep 0.1
    done
    stop "$sbcl_pid"
    sbcl_pid=""
  fi
  rm -rf "$work"
}
trap cleanup EXIT
trap 'echo "stopped" >&2; exit 1' INT TERM HUP

if [ -n "${DRIVE_AT:-}" ]; then
  ready="$DRIVE_AT"
else
  export CL_SOURCE_REGISTRY="$(source_registry "$root")"
  # A pipe whose writing end is ours alone holds SBCL's input open.  Not
  # a FIFO: SBCL on Windows reads one as ended.
  exec 3> >(exec sbcl --dynamic-space-size "$TEST_HEAP" --non-interactive \
    --eval '(require :asdf)' \
    --eval '(unless (find-package :ql)
              (let ((setup (merge-pathnames "quicklisp/setup.lisp"
                                            (user-homedir-pathname))))
                (when (probe-file setup) (load setup))))' \
    --eval '(ql:quickload "graph-db/gui" :silent t)' \
    --eval '(ql:quickload "lack-middleware-mount" :silent t)' \
    --load "$(native_path "$here/page/server.lisp")" \
    --eval "(graph-db/gui-page-drive:serve \"$(native_path "$work")\")" \
    > "$work/sbcl.log" 2>&1)
  sbcl_pid=$!
  fd_open=1

  ready=""
  for _ in $(seq 1 1800); do
    ready="$(sed -n 's/^READY //p' "$work/sbcl.log" | tail -1)"
    [ -n "$ready" ] && break
    kill -0 "$sbcl_pid" 2> /dev/null || break
    sleep 0.1
  done
  if [ -z "$ready" ]; then
    echo "the server did not start" >&2
    tail -20 "$work/sbcl.log" >&2
    exit 1
  fi
fi
root_port="${ready%% *}"
mounted_port="${ready##* }"

# What ON_HOST runs: this script in TREE, for the server at READY.  The
# checks come back on stderr and the pictures, as a tar, on stdout.  Its
# stdin ends when this end does; then it stops the run there.
far_end () { # TREE READY
  local shots run reader status
  cd "$1" || return 2
  shots="$(mktemp -d "${TMPDIR:-/tmp}/graph-db-gui-shots-XXXXXX")" || return 2
  exec 4<&0
  DRIVE_AT="$2" tests/gui/run-page-drive.sh "$shots" \
    < /dev/null >&2 4<&- &
  run=$!
  { while read -r _; do :; done <&4; kill "$run"; } > /dev/null 2>&1 &
  reader=$!
  wait "$run"
  status=$?
  kill "$reader" 2> /dev/null
  tar -C "$shots" -cf - .
  rm -rf "$shots"
  return "$status"
}

far_input () {
  local name
  declare -f far_end
  for name in CHROME DRIVE_ONLY; do
    [ -n "${!name:-}" ] && printf 'export %s=%q\n' "$name" "${!name}"
  done
  printf 'far_end %q %q; exit\n' "$ON_HOST_TREE" "$ready"
  # Until ssh is gone, or this script.
  while kill -0 $$ 2> /dev/null && echo 2> /dev/null; do sleep 1; done
}

if [ -n "${ON_HOST:-}" ]; then
  on_host -o ExitOnForwardFailure=yes \
    -R "127.0.0.1:$root_port:127.0.0.1:$root_port" \
    -R "127.0.0.1:$mounted_port:127.0.0.1:$mounted_port" \
    "$ON_HOST" bash -l -s \
    < <(far_input) 2>&1 > "$work/shots.tar" 3>&- &
  driver_pid=$!
  wait "$driver_pid"
  status=$?
  driver_pid=""
  if [ "$status" = 255 ]; then
    echo "the connection to $ON_HOST failed" >&2
    exit 1
  fi
  [ -s "$work/shots.tar" ] && tar -C "$shots" -xf "$work/shots.tar"
  exit "$status"
fi

"$chrome" $headless --remote-debugging-port=0 \
  --user-data-dir="$(native_path "$work/chrome")" \
  --no-first-run --hide-scrollbars about:blank \
  > "$work/chrome.log" 2>&1 3>&- &
browser_pid=$!

debug_port=""
for _ in $(seq 1 300); do
  debug_port="$(sed -n \
    's/.*DevTools listening on ws:\/\/[^:]*:\([0-9]*\)\/.*/\1/p' \
    "$work/chrome.log" | tail -1)"
  [ -n "$debug_port" ] && break
  kill -0 "$browser_pid" 2> /dev/null || break
  sleep 0.1
done
if [ -z "$debug_port" ]; then
  echo "the browser did not start" >&2
  tail -20 "$work/chrome.log" >&2
  exit 1
fi

node "$(native_path "$here/page/drive.mjs")" "$debug_port" \
  "http://127.0.0.1:$root_port/" \
  "http://127.0.0.1:$mounted_port/gui/" \
  "$(native_path "$shots")" 3>&- &
driver_pid=$!
wait "$driver_pid"
status=$?
driver_pid=""
exit "$status"
