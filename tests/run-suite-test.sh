#!/usr/bin/env bash
#
# Tests for tests/run-suite.sh, the one-suite-per-fresh-image runner, for
# how tests/windows.sh guards the disk, runs whole test systems and misses
# none, for tests/run-system-tests.sh, for tests/env.sh's program_of and
# temp_folder, and for what tests/store-exchange.sh refuses.
#
# Usage:
#   tests/run-suite-test.sh
#
# Prints one "ok"/"FAIL" line per check and exits non-zero if any failed.
# Each check that runs a suite compiles/loads graph-db/test in a fresh SBCL
# image, so the first run of a checkout is slow; later runs reuse the FASL
# cache (see "One FASL cache per checkout" in CLAUDE.md).

set -u
HERE="$(cd "$(dirname "$0")/.." && pwd -P)"
. "$HERE/tests/env.sh"
RUN="$HERE/tests/run-suite.sh"
# The checkout as SBCL names it.
TREE="$(native_path "$HERE")/"
fails=0

ok() { echo "ok   $*"; }
fail() { echo "FAIL $*"; fails=$((fails + 1)); }

# 1. A real suite runs green and reports a pass count.
out="$("$RUN" geohash-suite 2>&1)"
code=$?
if [ "$code" -eq 0 ] && printf '%s\n' "$out" | grep -q 'Pass:'; then
  ok "geohash-suite exits 0 and output contains 'Pass:'"
else
  fail "geohash-suite exits 0 and output contains 'Pass:' (exit $code)"
fi

# 2. That run loaded this checkout, not another one found through Quicklisp.
line="$(printf '%s\n' "$out" | grep -m1 '^graph-db from ')"
if [ "$line" = "graph-db from $TREE" ]; then
  ok "graph-db from names this checkout ($TREE)"
else
  fail "graph-db from names this checkout"
  echo "     want: graph-db from $TREE"
  echo "     got:  ${line:-no such line}"
fi

# 3. An unknown suite is refused, not silently reported green.
"$RUN" no-such-suite >/dev/null 2>&1
code=$?
if [ "$code" -eq 2 ]; then
  ok "no-such-suite exits 2"
else
  fail "no-such-suite exits 2 (got $code)"
fi

# 4. No argument prints usage to stderr and exits 2.
err="$("$RUN" 2>&1 >/dev/null)"
code=$?
if [ "$code" -eq 2 ] && printf '%s\n' "$err" | grep -qi 'usage'; then
  ok "no argument prints usage to stderr and exits 2"
else
  fail "no argument prints usage to stderr and exits 2 (exit $code)"
fi

# 5. tests/windows.sh starts no suite on a full disk, also when df names
# the disk with a space in it, or says nothing.
fake="$(mktemp -d "${TMPDIR:-/tmp}/graph-db-fake-df-XXXXXX")"
trap 'rm -rf "$fake"' EXIT
for says in 'C:/Users/An Na/Temp 104857600 94371840 10485760 90% /tmp' ''; do
  : >"$fake/says"
  [ -z "$says" ] || printf 'Filesystem\n%s\n' "$says" >"$fake/says"
  printf '#!/bin/sh\ncat "%s"\n' "$fake/says" >"$fake/df"
  chmod +x "$fake/df"
  out="$(TMPDIR="$fake" PATH="$fake:$PATH" \
         "$HERE/tests/windows.sh" perf-check-suite 2>&1)"
  if printf '%s\n' "$out" | grep -q 'not run: less than 20 GB free'; then
    ok "windows.sh starts nothing when df says '$says'"
  else
    fail "windows.sh starts nothing when df says '$says' (got: $out)"
  fi
done

# 6. A suite's files go to the folder windows.sh deletes, though the image
# was saved under another.  The log of a suite that fails is kept.
rm "$fake/df"
TMPDIR="$fake" "$HERE/tests/windows.sh" no-such-suite >/dev/null 2>&1
line="$(grep -h '^temporary files in' \
        "$fake"/graph-db-windows-*/no-such-suite.log)"
case "$line" in
  */tmp-no-such-suite/*) ok "windows.sh gives a suite its own folder" ;;
  *) fail "windows.sh gives a suite its own folder (got: $line)" ;;
esac

# 7. program_of tells the kill scripts what they are about to kill.
sbcl --noinform --non-interactive --eval '(sleep 60)' >/dev/null 2>&1 &
pid=$!
for _ in $(seq 100); do
  # Until it has replaced this shell's copy.
  [ "$(program_of "$pid")" = sbcl ] && break
  sleep 0.1
done
says="$(program_of "$pid")"
kill -9 "$pid"
wait "$pid" 2>/dev/null
gone="$(program_of "$pid" 2>&1)"
if [ "$says" = sbcl ] && [ -z "$gone" ]; then
  ok "program_of names a live SBCL, and nothing once it is gone"
else
  fail "program_of names a live SBCL ('$says'), and nothing after ('$gone')"
fi

# 8. A name with a "/" is a test system, another a suite, run from a saved
# image.  The temporary folder is a path as a user's own may be on Windows.
odd="$fake/An Na їжак"
mkdir "$odd"
out="$(TMPDIR="$odd" "$HERE/tests/windows.sh" graph-db/query-test \
       geohash-suite 2>&1)"
code=$?
if [ "$code" -eq 0 ] && [ -z "$(ls "$odd")" ] &&
   printf '%s\n' "$out" |
     grep -Eq '^ok graph-db/query-test \([1-9][0-9]* checks\)$' &&
   printf '%s\n' "$out" |
     grep -Eq '^ok geohash-suite \([1-9][0-9]* checks\)$'; then
  ok "windows.sh runs a system and a suite in a folder with an odd name"
else
  fail "windows.sh runs a system and a suite in a folder with an odd name" \
       "(exit $code, got: $out)"
fi

# 9. A system that cannot be loaded, or that checks nothing, has failed.
out="$(TMPDIR="$fake" "$HERE/tests/windows.sh" graph-db/no-such-test \
       graph-db/test-scratch 2>&1)"
code=$?
if [ "$code" -eq 1 ] &&
   printf '%s\n' "$out" | grep -q '^FAILED graph-db/no-such-test (' &&
   printf '%s\n' "$out" | grep -q '^FAILED graph-db/test-scratch (' &&
   grep -q 'graph-db/test-scratch ran no checks' \
     "$fake"/graph-db-windows-*/graph-db-test-scratch.log; then
  ok "windows.sh fails a system that is not there or checks nothing"
else
  fail "windows.sh fails a system that is not there or checks nothing" \
       "(exit $code, got: $out)"
fi

# 10. A system that takes too long is stopped, its SBCL with it.
real="$(command -v sbcl)"
printf '#!/bin/sh\necho $$ >"%s"\nexec "%s" "$@"\n' "$fake/pid" "$real" \
  >"$fake/sbcl"
chmod +x "$fake/sbcl"
out="$(TMPDIR="$fake" PATH="$fake:$PATH" SUITE_TIMEOUT=2 \
       "$HERE/tests/windows.sh" graph-db/query-test 2>&1)"
pid="$(cat "$fake/pid")"
for _ in $(seq 50); do
  [ -z "$(program_of "$pid" 2>/dev/null)" ] && break
  sleep 0.1
done
if [ "$out" = "FAILED graph-db/query-test (stopped after 2 s)" ] &&
   [ -n "$pid" ] && [ -z "$(program_of "$pid" 2>/dev/null)" ]; then
  ok "windows.sh stops a system that takes too long, and its SBCL"
else
  fail "windows.sh stops a system that takes too long (got: $out)"
fi

rm "$fake/sbcl"

# 11. A suite that checks nothing has failed.
(cd "$fake" && CL_SOURCE_REGISTRY="$(source_registry "$HERE")" \
   sbcl --dynamic-space-size "$TEST_HEAP" --non-interactive \
   --load "$HERE/tests/features.lisp" --eval '(require :asdf)' \
   --eval '(unless (find-package :ql)
             (load (merge-pathnames "quicklisp/setup.lisp"
                                    (user-homedir-pathname))))' \
   --eval '(asdf:load-system :graph-db/test)' \
   --eval '(eval (read-from-string
                  "(fiveam:def-suite graph-db/test::suite-of-nothing)"))' \
   --eval '(sb-ext:save-lisp-and-die "nothing.core")') >/dev/null 2>&1
out="$(cd "$fake" && RUN_SUITE_CORE=nothing.core "$RUN" suite-of-nothing 2>&1)"
code=$?
rm -f "$fake/nothing.core"
if [ "$code" -eq 1 ] &&
   printf '%s\n' "$out" | grep -q 'suite-of-nothing ran no checks'; then
  ok "a suite that checks nothing exits 1"
else
  fail "a suite that checks nothing exits 1 (exit $code)"
fi

# 12. A suite that windows.sh never came to is not passed over: xargs stops
# when what it runs is killed.  This one stops after the first; it
# is bash's, as sh drops the functions that bash exports.
printf '#!%s\nhead -n 1 | "%s" "$@"\nexit 125\n' "$(command -v bash)" \
  "$(command -v xargs)" >"$fake/xargs"
chmod +x "$fake/xargs"
out="$(TMPDIR="$fake" PATH="$fake:$PATH" "$HERE/tests/windows.sh" \
       geohash-suite perf-check-suite 2>&1)"
code=$?
rm "$fake/xargs"
if [ "$code" -eq 1 ] && printf '%s\n' "$out" | grep -q '^ok geohash-suite (' &&
   printf '%s\n' "$out" | grep -q '^FAILED perf-check-suite ('; then
  ok "windows.sh fails a suite that it never came to"
else
  fail "windows.sh fails a suite that it never came to (exit $code, got: $out)"
fi

# 13. The temporary folder may be named from the current one.
out="$(cd "$fake" && mkdir near && TMPDIR=near "$HERE/tests/windows.sh" \
       geohash-suite 2>&1)"
code=$?
if [ "$code" -eq 0 ] && [ -z "$(ls "$fake/near")" ]; then
  ok "windows.sh takes a relative TMPDIR"
else
  fail "windows.sh takes a relative TMPDIR (exit $code, got: $out)"
fi

# 14. store-exchange.sh writes no archive that it has not read to the end
# and found clean, and leaves the one that was there.  These stores hold
# the user's name, and in the second run gzip cannot unpack.
printf '#!/bin/sh\nmkdir -p %s\nid -un >"%s/open/name"\n' \
  "'$fake/made/closed' '$fake/made/open' '$fake/made/killed'" "$fake/made" \
  >"$fake/sbcl"
chmod +x "$fake/sbcl"
echo old >"$fake/kept.tar.gz"
named="$(TMPDIR="$fake" PATH="$fake:$PATH" "$HERE/tests/store-exchange.sh" \
         "$fake/kept.tar.gz" "$fake/made" 2>&1)"
code=$?
printf '#!/bin/sh\ncase "$1" in -d*) exit 1 ;; esac\nexec "%s" "$@"\n' \
  "$(command -v gzip)" >"$fake/gzip"
chmod +x "$fake/gzip"
unread="$(TMPDIR="$fake" PATH="$fake:$PATH" "$HERE/tests/store-exchange.sh" \
          "$fake/kept.tar.gz" "$fake/made" 2>&1)"
code="$code $?"
rm "$fake/sbcl" "$fake/gzip"
if [ "$code" = "1 1" ] && [ "$(cat "$fake/kept.tar.gz")" = old ] &&
   printf '%s\n' "$named" | grep -q '^not kept: .* the name '; then
  ok "store-exchange.sh keeps the old archive when the new one is refused"
else
  fail "store-exchange.sh keeps the old archive when the new one is refused" \
       "(exits $code, got: $named; $unread)"
fi

# 15. A Lisp started after temp_folder keeps its temporary files there: on
# Windows it does not read TMPDIR (#10100).
mkdir "$fake/its own"
got="$(temp_folder "$fake/its own"
       sbcl --noinform --non-interactive --eval '(require :asdf)' \
         --eval '(princ (uiop:native-namestring (uiop:temporary-directory)))' |
       tr '\\' / | tr -d '\r')"
want="$(native_path "$fake/its own")"
if [ "${got%/}" = "$want" ]; then
  ok "temp_folder is where a Lisp has its temporary files"
else
  fail "temp_folder is where a Lisp has its temporary files" \
       "(want: $want, got: $got)"
fi

if [ "$fails" -ne 0 ]; then
  echo "$fails check(s) failed"
  exit 1
fi
echo "all checks passed"
exit 0
