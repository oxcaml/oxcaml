# This file is sourced at the start and end of each cram test. It installs stracing around
# Merlin and uses that to assert when the cram test has finished that all disk io went
# through Merlin_workspace.Io.

MERLIN_TEST_SERVER=$(command -v ocamlmerlin-server.real)
export MERLIN_TEST_SERVER MERLIN_WORKSPACE_CHECK=1

# Only strace on linux.
if [ "$(uname -s)" = Linux ]; then
  MERLIN_TEST_STRACE=$(command -v strace) || MERLIN_TEST_STRACE=
  MERLIN_TEST_TRACE=$(mktemp -d)
  mkdir "$MERLIN_TEST_TRACE/traces" "$MERLIN_TEST_TRACE/launches" \
    "$MERLIN_TEST_TRACE/tmp"
  export MERLIN_TEST_STRACE MERLIN_TEST_TRACE TMPDIR="$MERLIN_TEST_TRACE/tmp"
  merlin_test_check=$(command -v check-workspace-reads)
  trap '"$merlin_test_check" "$MERLIN_TEST_TRACE" >&2 || exit 1
        rm -rf "$MERLIN_TEST_TRACE"; exit 0' EXIT
fi
