#!/usr/bin/env bash
#
# A claim family that adopts the form with links while its claims are
# already stored (GH #630; design 5.8 of
# docs/superpowers/specs/2026-12-14-claims-as-edges-design.md).
#
# Two images, because a class is image-wide: image one declares the
# family without :LINKS and writes a store; image two declares it with
# :LINKS T, opens that store, and checks that the old claims are read
# by subject, object, producer and vocabulary, that a link claim is
# written beside them, and that the representation rules hold.
#
# Usage: tests/spacetime/adopt-links.sh
# Exits 0 when every check passed, 1 otherwise.

set -u

HERE="$(cd "$(dirname "$0")/../.." && pwd -P)"
. "$HERE/tests/env.sh"
# This checkout's systems, unless the caller named a registry (CI adds
# its dependency checkouts).
export CL_SOURCE_REGISTRY="${CL_SOURCE_REGISTRY:-$(source_registry "$HERE")}"

ROOT="$(mktemp -d "${TMPDIR:-/tmp}/graph-db-adopt-links-XXXXXX")"
trap 'rm -rf "$ROOT"' EXIT
export ADOPT_ROOT="$(native_path "$ROOT")"

run() {
  sbcl --dynamic-space-size "$TEST_HEAP" --non-interactive --no-userinit \
    --load "$HERE/tests/spacetime/adopt/$1" 2>&1 |
    grep -E '^(ok  |FAIL|adopt-links:|  error:)'
  return "${PIPESTATUS[0]}"
}

run write-old.lisp || { echo "adopt-links: image one failed"; exit 1; }
run open-new.lisp || exit 1
