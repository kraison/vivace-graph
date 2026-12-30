#!/usr/bin/env bash
#
# Save an SBCL image with the engine in it, start it three times on one
# store, and check that no start writes over what another stored, and
# that no two starts make the same id (GH #10028).  An image carries
# every random state it was saved with, so an id drawn from one comes
# round again at each start.
#
# Usage: tests/saved-image-ids.sh
#
# SI_TREE names another checkout to load graph-db from.  Exits 0 only
# when every node of every start is there and every id is new.
set -u

HERE="$(cd "$(dirname "$0")/.." && pwd -P)"
. "$HERE/tests/env.sh"
if [ -n "${SI_TREE:-}" ]; then
  export CL_SOURCE_REGISTRY="$(source_registry "$SI_TREE")"
else
  export CL_SOURCE_REGISTRY="${CL_SOURCE_REGISTRY:-$(source_registry "$HERE")}"
fi

si_made="$(mktemp -d "${TMPDIR:-/tmp}/graph-db-saved-image-XXXXXX")"
trap 'rm -rf -- "${si_made:?}"' EXIT
temp_folder "$si_made"
SI_ROOT="$(native_path "$si_made")/"
export SI_ROOT
out="${SI_ROOT}out"

# The ids are used once before the save, so that a state made at the
# first use is in the image too.  Its bare name: tests/env.sh says why.
(cd "$si_made" && sbcl --noinform --non-interactive \
     --load "$HOME/quicklisp/setup.lisp" \
     --eval '(asdf:load-system :graph-db/core)' \
     --load "$HERE/tests/saved-image-ids.lisp" \
     --eval '(progn (graph-db::gen-v8-uuid 1) (graph-db::gen-op-id)
                    (graph-db::gen-id) (graph-db::gen-vertex-id))' \
     --eval '(sb-ext:save-lisp-and-die "image")') \
     > "${SI_ROOT}build.log" 2>&1
[ -s "${SI_ROOT}image" ] || {
  echo "saved-image-ids: no image was saved" >&2
  tail -20 "${SI_ROOT}build.log" >&2
  exit 2
}

: > "$out"
for start in 1 2 3; do
  (cd "$si_made" &&
   sbcl --core image --noinform --dynamic-space-size 2048 \
        --no-userinit --non-interactive \
        --eval "(graph-db::si-start $start)") > "${SI_ROOT}log" 2>&1
  grep -a "^START \|^ID " "${SI_ROOT}log" >> "$out"
  grep -a -q "^START $start " "${SI_ROOT}log" || {
    echo "saved-image-ids: start $start failed" >&2
    tail -20 "${SI_ROOT}log" >&2
    exit 1
  }
done

status=0
for start in 1 2 3; do
  line="START $start vertices $((2 * start)) edges $start"
  if ! grep -q "^$line\$" "$out"; then
    echo "saved-image-ids: wanted \"$line\", got" \
         "\"$(grep "^START $start " "$out")\""
    status=1
  fi
done
for kind in tagged op plain vertex; do
  n="$(grep "^ID $kind " "$out" | sort -u | wc -l | tr -d ' ')"
  if [ "$n" -ne 3 ]; then
    echo "saved-image-ids: three starts made $n different $kind ids"
    status=1
  fi
done
[ "$status" -eq 0 ] && echo "saved-image-ids: ok"
exit "$status"
