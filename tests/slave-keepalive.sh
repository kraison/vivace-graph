#!/usr/bin/env bash
#
# GH #552: run the slave connection suite in a user network namespace,
# where a-slave-notices-a-master-that-vanished may drop the master's
# packets with nft, as a master whose host lost power would.  Outside a
# namespace that test skips.
#
# Usage: tests/slave-keepalive.sh
# Needs unshare(1) with unprivileged user namespaces, and nft(8).
# Exits as tests/run-suite.sh does.

set -u
HERE="$(cd "$(dirname "$0")/.." && pwd -P)"
exec unshare -rn bash -c \
  'ip link set lo up && VG_NETNS=1 exec "$1/tests/run-suite.sh" slave-connection-suite' \
  bash "$HERE"
