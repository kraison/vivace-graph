#!/usr/bin/env bash
#
# The four replication runs, which no suite holds: their ends are separate
# processes (tests/README.md, #10011).
#
# Usage:
#   tests/replication-runs.sh [here]   # both ends on this host
#   tests/replication-runs.sh master   # the master or hub on ON_HOST
#   tests/replication-runs.sh slave    # the slave or the devices there
#
# ON_HOST and ON_HOST_TREE name the other host and this commit's checkout
# there, as tests/on-host.sh says.  With "master" the ends here connect to
# that host's ports 23000 to 24999.  With "slave" an ssh tunnel brings the
# ends there back to this host, through a firewall that lets nothing in.
#
# Prints "ok RUN (N checks)" or "FAILED RUN (its log)".  Exits 0 when every
# run passed; otherwise the logs stay, and the folder on ON_HOST.

set -u
HERE="$(cd "$(dirname "$0")/.." && pwd -P)"
cd "$HERE" || exit 1               # REPL_*_LISP_CMD is split at spaces
. tests/env.sh
export CL_SOURCE_REGISTRY="$(source_registry "$HERE")"

where="${1:-here}"
case "$where" in
  here) ;;
  master | slave) : "${ON_HOST:?}" "${ON_HOST_TREE:?}" ;;
  *)
    sed -n '3,/^$/s/^# \{0,1\}//p' "$0" >&2
    exit 2
    ;;
esac

LOGS="$(mktemp -d "${TMPDIR:-/tmp}/graph-db-runs-XXXXXX")"
export TMPDIR="$LOGS"
port=$((23000 + RANDOM % 1990))
on_host() {
  ssh -o BatchMode=yes -o ConnectTimeout=15 "$@" "$ON_HOST" bash -s
}

# The ends wait a minute for each other, and compiling takes longer.
compile() {
  sbcl --non-interactive --eval '(require :asdf)' \
    --eval '(unless (find-package :ql)
              (load (merge-pathnames "quicklisp/setup.lisp"
                                     (user-homedir-pathname))))' \
    --eval '(asdf:load-system :graph-db)' </dev/null
}
if ! compile >"$LOGS/compile.log" 2>&1; then
  echo "FAILED to load graph-db ($LOGS/compile.log)"
  exit 1
fi

tunnel=""
if [ "$where" != here ]; then
  ON_HOST_DIR="$({
    declare -f compile
    printf 'cd %q && . tests/env.sh || exit 1\n' "$ON_HOST_TREE"
    echo 'export CL_SOURCE_REGISTRY="$(source_registry "$PWD")"'
    echo 'compile >&2 && mktemp -d /tmp/graph-db-runs-XXXXXX'
  } | on_host 2>"$LOGS/on-host.log")"
  if [ -z "$ON_HOST_DIR" ]; then
    echo "FAILED to load graph-db on the other host ($LOGS/on-host.log)"
    exit 1
  fi
  export ON_HOST ON_HOST_TREE ON_HOST_DIR
fi
case "$where" in
  master)
    export REPL_MASTER_LISP_CMD=tests/on-host.sh
    export REPL_HUB_LISP_CMD=tests/on-host.sh
    # The address behind a name of ssh's own.
    export REPL_MASTER_HOST="$(ssh -G "$ON_HOST" |
                               awk '$1 == "hostname" {print $2}')"
    ;;
  slave)
    export REPL_SLAVE_LISP_CMD=tests/on-host.sh
    export REPL_DEVICE_LISP_CMD=tests/on-host.sh
    back=()
    for n in 1 2 3 4; do
      back+=(-R "$((port + n)):127.0.0.1:$((port + n))")
    done
    ssh -N -o BatchMode=yes -o ConnectTimeout=15 -o ServerAliveInterval=15 \
      -o ExitOnForwardFailure=yes "${back[@]}" "$ON_HOST" \
      </dev/null >"$LOGS/tunnel.log" 2>&1 &
    tunnel=$!
    trap 'kill "$tunnel" 2>/dev/null' EXIT
    ;;
esac

failed=""
for run in replication/run-replication-test peer-replication/run-peer-test \
           peer-replication-push/run-push-test \
           peer-replication-multi/run-multi-peer-test; do
  port=$((port + 1))
  log="$LOGS/${run##*/}.log"
  if REPL_PORT="$port" "tests/$run.sh" >"$log" 2>&1 </dev/null; then
    echo "ok ${run##*/} ($(grep -c '^ *ok ' "$log") checks)"
  else
    echo "FAILED ${run##*/} ($log)"
    failed=yes
  fi
done

if [ -n "$failed" ]; then
  [ "$where" = here ] || echo "on the other host: $ON_HOST_DIR"
  exit 1
fi
if [ "$where" != here ]; then
  printf 'rm -rf %q\n' "${ON_HOST_DIR:?}" | on_host
fi
rm -rf "$LOGS"
exit 0
