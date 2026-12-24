#!/usr/bin/env bash
#
# Make the fixture of tests/store-exchange-tests.lisp for the system this
# runs on (GH #10010).  tests/README.md says when.
#
# Usage:
#   tests/store-exchange.sh FILE DIR
#
#   tests/store-exchange.sh tests/fixtures/store-from-linux.tar.gz \
#     /var/tmp/store-exchange
#   tests/store-exchange.sh tests/fixtures/store-from-windows.tar.gz \
#     C:/store-exchange
#
# DIR must not exist: the stores are made there, packed into FILE and
# deleted.  A store keeps the path it was made in, and the repository is
# public, so take a DIR that says nothing.  FILE is written last, and not
# when it would hold this user's name, home folder or machine's name, or be
# larger than 100 KB.
#
# Exits 0 when FILE is made, 1 when it is not, 2 without its arguments.

set -u

if [ "$#" -ne 2 ]; then
  echo "usage: $0 FILE DIR" >&2
  exit 2
fi

HERE="$(cd "$(dirname "$0")/.." && pwd -P)"
. "$HERE/tests/env.sh"
export CL_SOURCE_REGISTRY="$(source_registry "$HERE")"
FILE="$1"
DIR="$2"

# Alone in its making, so that nothing of someone else's is deleted.
if ! mkdir "$DIR"; then
  exit 1
fi
LOG="$(mktemp "${TMPDIR:-/tmp}/graph-db-store-exchange-XXXXXX")"
PACKED="$LOG.tar.gz"
trap 'rm -rf "$DIR"; rm -f "$PACKED" "$LOG.tar"' EXIT

# Each in a process of its own, which ends before a store is closed, and
# not from a saved image: those make the same node ids (#10028).
make_store() {
  sbcl --dynamic-space-size "$TEST_HEAP" --non-interactive \
    --load "$HERE/tests/features.lisp" \
    --eval '(require :asdf)' \
    --eval '(unless (find-package :ql)
              (load (merge-pathnames "quicklisp/setup.lisp"
                                     (user-homedir-pathname))))' \
    --eval '(asdf:load-system :graph-db/test)' \
    --eval "(graph-db/test::%sx-make \"$(native_path "$DIR")/$1/\" :$2)" \
    >>"$LOG" 2>&1
}

if ! { make_store closed closed && make_store open open &&
       make_store killed closed && make_store killed killed; }; then
  echo "a store could not be made ($LOG)"
  exit 1
fi
rm -f "$DIR/killed/moved.snap"

if ! (cd "$DIR" && tar -S --owner=0 --group=0 --numeric-owner -czf - \
        closed open killed) >"$PACKED" ||
   ! gzip -dc "$PACKED" >"$LOG.tar"; then
  echo "the stores could not be packed"
  exit 1
fi

# The list of files and all that is in them.
for name in "$(id -un)" "${USERNAME:-}" "$(basename "$HOME")" \
            "$(hostname)" "${COMPUTERNAME:-}"; do
  [ -n "$name" ] || continue
  LC_ALL=C grep -aiqF -e "$name" "$LOG.tar"
  # 1: read to its end, and not there.
  if [ "$?" -ne 1 ]; then
    echo "not kept: $FILE would hold the name $name"
    exit 1
  fi
done

size="$(wc -c <"$PACKED")"
if [ "$size" -gt 100000 ]; then
  echo "not kept: $FILE would be $size bytes"
  exit 1
fi
cp "$PACKED" "$FILE" || exit 1
rm -f "$LOG"
echo "$FILE: $((size)) bytes"
