#!/bin/bash
# Drive the explorer mockup in a headless browser: find, read, walk,
# fold, and the page in a frame and narrow.
#   docs/mockups/2026-12-09-explorer-drive.sh [SHOT-DIR]
# Needs node 22 and a Chromium headless shell (CHROME names one).
# The mockup has no document skeleton of its own, so it is wrapped
# in one first, as the artifact viewer does; the drawing library is
# the GUI's vendored copy, so the run needs no network.
set -u
here="$(cd "$(dirname "$0")" && pwd)"
src="$here/2026-12-09-explorer.html"
lib="$here/../../gui/static/vendor/cytoscape.min.js"
work="$(mktemp -d)"
shots="${1:-$work/shots}"
mkdir -p "$shots" "$work/chrome"
cp "$lib" "$work/cytoscape.min.js"
{
  printf '<!doctype html>\n<html lang="en"><head><meta charset="utf-8">\n'
  printf '<meta name="viewport" content="width=device-width, initial-scale=1, viewport-fit=cover">\n'
  printf '<style>[hidden]{display:none!important}body{margin:0}</style>\n'
  printf '<script src="cytoscape.min.js"></script>\n'
  printf '</head><body>\n'
  cat "$src"
  printf '\n</body></html>\n'
} > "$work/page.html"
chrome="${CHROME:-$(ls -d "$HOME"/.cache/ms-playwright/chromium_headless_shell-*/chrome-headless-shell-linux64/chrome-headless-shell | tail -1)}"
port=9378
"$chrome" --remote-debugging-port="$port" --user-data-dir="$work/chrome" \
  --no-first-run --hide-scrollbars about:blank > "$work/chrome.log" 2>&1 &
pid=$!
node "$here/2026-12-09-explorer-drive.mjs" "$port" \
  "file://$work/page.html" "$shots"
status=$?
kill "$pid" 2> /dev/null
wait "$pid" 2> /dev/null
echo "screenshots in $shots"
exit "$status"
