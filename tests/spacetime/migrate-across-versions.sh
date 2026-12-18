#!/usr/bin/env bash
#
# The store's one migration across engine versions (GH #636; design
# docs/superpowers/specs/2026-12-17-store-migration-design.md, 12).
#
# Two images.  Image one loads the engine at this unit's base commit,
# from a scratch worktree, and writes a store in the old forms under a
# system clock, recording what its readers answer.  Image two loads
# this checkout, declares the relations links, and checks that a plain
# open refuses the store, that :MIGRATE moves it, and that every
# recorded answer holds.
#
# Usage: tests/spacetime/migrate-across-versions.sh
# Exits 0 when every check passed, 1 otherwise.  The base commit must
# be in this repository (CI fetches it).  MIGRATE_DEPS_REGISTRY may
# name the dependency checkouts as CL_SOURCE_REGISTRY entries.

set -u

BASE=c2a61ca2a076895e77d047f5032a44af65040ce1
HERE="$(cd "$(dirname "$0")/../.." && pwd -P)"
DEPS="${MIGRATE_DEPS_REGISTRY:-}"

ROOT="$(mktemp -d "${TMPDIR:-/tmp}/graph-db-migrate-XXXXXX")" ||
  { echo "migrate: cannot make a scratch directory"; exit 1; }
# ${ROOT:?} aborts the removal if ROOT is ever empty: never rm -rf /.
cleanup() {
  git -C "$HERE" worktree remove --force "${ROOT:?}/old" >/dev/null 2>&1
  rm -rf "${ROOT:?}"
}
trap cleanup EXIT
export MIGRATE_ROOT="$ROOT"

git -C "$HERE" worktree add --detach "$ROOT/old" "$BASE" >/dev/null 2>&1 ||
  { echo "migrate: cannot check out the base commit $BASE"; exit 1; }

run() {
  CL_SOURCE_REGISTRY="$1//:$DEPS" \
    sbcl --dynamic-space-size 4096 --non-interactive --no-userinit \
      --load "$HERE/tests/spacetime/migrate/$2" 2>&1 |
    grep -E '^(ok  |FAIL|migrate:|  error:)'
  return "${PIPESTATUS[0]}"
}

run "$ROOT/old" write-old.lisp || { echo "migrate: image one failed"; exit 1; }
run "$HERE" migrate-new.lisp || exit 1
