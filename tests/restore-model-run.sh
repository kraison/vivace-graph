#!/usr/bin/env bash
#
# One run of the model-based test of checkpoints and restores (GH
# #10120; tests/restore-model-tests.lisp), on disk and in memory: the
# run that a failure of restore-model-suite names, or a longer one.
#
# Usage:
#   tests/restore-model-run.sh SEED STEPS
#
# It exits as tests/run-suite.sh does.
set -u
if [ "$#" -lt 2 ]; then
  echo "usage: $0 SEED STEPS" >&2
  exit 2
fi
HERE="$(cd "$(dirname "$0")/.." && pwd -P)"
RESTORE_MODEL_SEED="$1" RESTORE_MODEL_STEPS="$2" \
  exec "$HERE/tests/run-suite.sh" restore-model-suite
