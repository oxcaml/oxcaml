#!/usr/bin/env bash

#**************************************************************************#
#*                                                                        *#
#*                                 OCaml                                  *#
#*                                                                        *#
#*                  Jacob Van Buren, Jane Street, New York                *#
#*                                                                        *#
#*   Copyright 2026 Jane Street Group LLC                                 *#
#*                                                                        *#
#*   All rights reserved.  This file is distributed under the terms of    *#
#*   the GNU Lesser General Public License version 2.1, with the          *#
#*   special exception on linking described in the file LICENSE.          *#
#*                                                                        *#
#**************************************************************************#

# After the upstream testsuite failed in a build.yml job, print the commands
# that run the failed tests again locally, with the job's configure arguments
# and variables. In a workflow they are also added to the job summary.
#
# Usage: summarize-ocamltest.sh [LOG]
#   LOG defaults to _runtest/testsuite/_log.
#
# Environment (all optional):
#   MATRIX_CC   the C compiler that configure was given through CC
#   BUILD_OCAMLPARAM, OCAMLPARAM, OCAMLRUNPARAM, USE_RUNTIME, CODEGEN_VARIANT
#               as given to the step that ran the testsuite
#   GITHUB_WORKSPACE
#               the tree as configure was given it, if not $PWD

set -euo pipefail
export LC_ALL=C
usage() { echo "Usage: $0 [LOG]" >&2; exit 1; }
[ $# -le 1 ] || usage
log=${1:-_runtest/testsuite/_log}
max_listed=50

# Quote $1 for a shell unless it plainly needs no quoting.
quote() {
  local q="'" escaped="'\\''"
  case $1 in
    '' | *[!A-Za-z0-9_,.=:+/@%-]*) printf "'%s'" "${1//$q/$escaped}" ;;
    *) printf '%s' "$1" ;;
  esac
}

# Print "export" and the variables named by the arguments that are not empty.
exports() {
  local variable settings=''
  for variable in "$@"; do
    if [ -n "${!variable:-}" ]; then
      settings+=" $variable=$(quote "${!variable}")"
    fi
  done
  if [ -n "$settings" ]; then
    echo "export$settings"
  fi
}

summary() {
  local report tests='' test arguments listed=0 unlisted=0
  # shellcheck disable=SC2016 # the reader's shell expands $PWD
  local quoted_pwd='"$PWD"'
  if [ -f "$log" ]; then
    # The report of a log lists the tests that failed, and then fails.
    report=$(awk -f testsuite/summarize.awk < "$log") || true
    tests=$(sed -n \
      -e '/^List of failed tests:$/,/^$/s|^    |testsuite/|p' \
      -e '/^List of unexpected errors:$/,/^$/s|^    |testsuite/|p' \
      <<< "$report")
  fi
  if [ -z "$tests" ]; then
    echo 'The upstream testsuite failed, and the report of its log lists no' \
      'failed test: see the output of the step "Run upstream testsuite".'
    return
  fi
  echo 'Tests of the upstream testsuite failed. To run them again in a clean' \
    'tree (see "Reproducing a CI job locally" in HACKING.md for what else' \
    'the job sets up):'
  echo
  echo '```'
  # The job has these variables empty or unset where its matrix entry does
  # not set them.
  echo 'unset BUILD_OCAMLPARAM OCAMLPARAM USE_RUNTIME CODEGEN_VARIANT' \
    'OCAMLRUNPARAM'
  if [ -f Makefile.config ]; then
    # The arguments as configure recorded them, the tree as "$PWD".
    arguments=$(sed -n 's/^CONFIGURE_ARGS=//p' Makefile.config)
    arguments=${arguments//"${GITHUB_WORKSPACE:-$PWD}"/$quoted_pwd}
    echo autoconf
    echo "${MATRIX_CC:+CC=$(quote "$MATRIX_CC") }./configure $arguments"
  fi
  # As in the job, the build runs without OCAMLRUNPARAM. It is the same for
  # every codegen variant: CODEGEN_VARIANT selects the one that the tests
  # run for.
  exports BUILD_OCAMLPARAM OCAMLPARAM USE_RUNTIME
  echo 'make compiler'
  exports CODEGEN_VARIANT OCAMLRUNPARAM
  while IFS= read -r test; do
    # A command only for a test file of this tree whose name a shell and
    # make take literally: the report cuts a name at a quote, for one.
    case $test in
      *[!A-Za-z0-9_./+-]* | *..*) ;;
      testsuite/tests/*)
        if [ -f "$test" ] && [ "$listed" -lt "$max_listed" ]; then
          echo "make test-one TEST=$test"
          listed=$((listed + 1))
          continue
        fi ;;
    esac
    unlisted=$((unlisted + 1))
  done <<< "$tests"
  echo '```'
  if [ "$unlisted" -gt 0 ]; then
    echo
    echo "Failed tests not listed here: $unlisted (see the output of the" \
      'step "Run upstream testsuite").'
  fi
}

summary | tee -a "${GITHUB_STEP_SUMMARY:-/dev/null}"
