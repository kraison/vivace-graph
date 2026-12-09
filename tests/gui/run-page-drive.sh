#!/usr/bin/env bash
# Drive the GUI's page in a headless browser (GH #580, unit 2 task 1).
#   tests/gui/run-page-drive.sh [SHOT-DIR]
# Exits 0 when every check passed, 1 when one failed, the page logged
# an error, SBCL died or READY never came, and 2 when node, SBCL or the
# browser is missing (it says which).  Every wait has a time limit; on
# exit SBCL and the browser are stopped and the scratch is removed.

set -u

here="$(cd "$(dirname "$0")" && pwd -P)"
root="$(cd "$here/../.." && pwd -P)"

need () {
  if ! command -v "$1" > /dev/null 2>&1; then
    echo "missing $1: $2" >&2
    exit 2
  fi
}
need node "node 22 is required"
need sbcl "SBCL is required"

chrome="${CHROME:-}"
if [ -z "$chrome" ]; then
  for candidate in \
    "$HOME"/.cache/ms-playwright/chromium_headless_shell-*/\
chrome-headless-shell-linux64/chrome-headless-shell; do
    [ -x "$candidate" ] && chrome="$candidate"
  done
fi
if [ -z "$chrome" ] || [ ! -x "$chrome" ]; then
  echo "missing browser: no Chromium headless shell; set CHROME" >&2
  exit 2
fi

work="$(mktemp -d "${TMPDIR:-/tmp}/graph-db-gui-page-XXXXXX")"
shots="${1:-$work/shots}"
mkdir -p "$shots" "$work/chrome"
fifo="$work/stdin"
mkfifo "$fifo"

sbcl_pid=""
browser_pid=""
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
trap cleanup EXIT INT TERM

export CL_SOURCE_REGISTRY="$root//:"
sbcl --dynamic-space-size 16384 --non-interactive \
  --eval '(require :asdf)' \
  --eval '(unless (find-package :ql)
            (let ((setup (merge-pathnames "quicklisp/setup.lisp"
                                          (user-homedir-pathname))))
              (when (probe-file setup) (load setup))))' \
  --eval '(ql:quickload "graph-db/gui" :silent t)' \
  --eval '(ql:quickload "lack-middleware-mount" :silent t)' \
  --load "$here/page/server.lisp" \
  --eval "(graph-db/gui-page-drive:serve \"$work\")" \
  < "$fifo" > "$work/sbcl.log" 2>&1 &
sbcl_pid=$!
exec 3<> "$fifo"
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
root_port="${ready%% *}"
mounted_port="${ready##* }"

"$chrome" --remote-debugging-port=0 --user-data-dir="$work/chrome" \
  --no-first-run --hide-scrollbars about:blank \
  > "$work/chrome.log" 2>&1 &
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

node "$here/page/drive.mjs" "$debug_port" \
  "http://127.0.0.1:$root_port/" \
  "http://127.0.0.1:$mounted_port/gui/" \
  "$shots"
status=$?
exit "$status"
