# What the test runners share (#10003).  Sourced, not run.
#
#   native_path PATH             PATH as SBCL reads it
#   source_registry DIR [EXTRA]  a CL_SOURCE_REGISTRY for the tree DIR
#   TEST_HEAP                    MB, for --dynamic-space-size
#
# On Windows the runners run in Git Bash, and SBCL is a native program:
# it reads C:/..., and splits CL_SOURCE_REGISTRY at ";".

native_path() {
  if command -v cygpath >/dev/null 2>&1; then
    cygpath -m "$1"
  else
    printf '%s\n' "$1"
  fi
}

# EXTRA goes in as it is: more entries, each with its separator.  The
# empty entry at the end stands for the inherited configuration.
source_registry() {
  if command -v cygpath >/dev/null 2>&1; then
    printf '%s//;%s\n' "$(native_path "$1")" "${2:-}"
  else
    printf '%s//:%s\n' "$1" "${2:-}"
  fi
}

# Windows counts a heap against RAM and the page file (docs/windows.md).
if command -v cygpath >/dev/null 2>&1; then
  TEST_HEAP="${GRAPH_DB_TEST_HEAP:-2048}"
else
  TEST_HEAP="${GRAPH_DB_TEST_HEAP:-16384}"
fi
