# What the test runners share (#10003).  Sourced, not run.
#
#   native_path PATH             PATH as SBCL reads it
#   source_registry DIR [EXTRA]  a CL_SOURCE_REGISTRY for the tree DIR
#   program_of PID               its program's name, or nothing: it is gone
#   library_image DIR FILE       save an SBCL image, FILE, that has loaded
#                                what DIR's graph-db/core depends on
#   temp_folder DIR              what is started from here on keeps its
#                                temporary files in DIR
#   TEST_HEAP                    MB, for --dynamic-space-size
#
# And it makes a relative TMPDIR absolute.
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

# Git Bash's ps has no -o; there the path is in /proc.  macOS's ps prints
# the program's whole path, Linux's its name.
program_of() {
  local path
  if [ -e /proc/self/exename ]; then
    path="$(cat "/proc/$1/exename" 2>/dev/null)"
  else
    path="$(ps -o comm= -p "$1")"
  fi
  printf '%s\n' "${path##*/}"
}

# Windows' own programs read TEMP and TMP, and no TMPDIR.
temp_folder() {
  export TMPDIR="$1"
  if command -v cygpath >/dev/null 2>&1; then
    export TEMP="$(native_path "$1")" TMP="$(native_path "$1")"
  fi
}

# SBCL on Windows cannot open an image by a path with letters outside the
# system's code page, as a user's folder may have.  So the runners save and
# start theirs by its bare name, in its own folder.
#
# Without the engine itself: every start of an image that held it would
# make the same node ids (#10028).
library_image() {
  local registry
  registry="$(source_registry "$1")"
  (cd "$(dirname "$2")" &&
   CL_SOURCE_REGISTRY="$registry" sbcl --non-interactive \
    --eval '(require :asdf)' \
    --eval '(unless (find-package :ql)
              (let ((setup (merge-pathnames "quicklisp/setup.lisp"
                                            (user-homedir-pathname))))
                (when (probe-file setup) (load setup))))' \
    --eval '(asdf:operate (quote asdf:prepare-op) :graph-db/core)' \
    --eval "(sb-ext:save-lisp-and-die \"$(basename "$2")\")")
}

# The runners change folders, and a relative one would move with them.
if [ -n "${TMPDIR:-}" ] && [ -d "$TMPDIR" ]; then
  TMPDIR="$(cd "$TMPDIR" && pwd)"
fi

# Windows counts a heap against RAM and the page file (docs/windows.md).
if command -v cygpath >/dev/null 2>&1; then
  TEST_HEAP="${GRAPH_DB_TEST_HEAP:-2048}"
else
  TEST_HEAP="${GRAPH_DB_TEST_HEAP:-16384}"
fi
