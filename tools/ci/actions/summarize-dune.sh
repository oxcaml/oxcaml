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

# After the dune tests or the build of the minimizer failed in a build.yml
# job that tests a build made by another job, print the commands that run
# them again locally, with the job's configure arguments and variables, and
# the places where dune reported an error. In a workflow they are also
# added to the job summary.
#
# Usage: summarize-dune.sh TARGET [LOG]
#   TARGET names what failed: `runtest` for the dune tests, or `minimizer`.
#   The commands end with `make TARGET-no-rebuild`, which the job ran.
#   LOG is the output of the step that failed, if the step kept it.
#
# Environment (all optional):
#   MATRIX_CC   the C compiler that configure was given through CC
#   BUILD_OCAMLPARAM, OCAMLRUNPARAM, CODEGEN_VARIANT
#               as given to the step that failed
#   GITHUB_WORKSPACE
#               the tree as configure was given it, if not $PWD

set -euo pipefail
export LC_ALL=C
usage() { echo "Usage: $0 runtest|minimizer [LOG]" >&2; exit 1; }
[ $# -ge 1 ] && [ $# -le 2 ] || usage
target=$1
log=${2:-}
max_listed=50
case $target in
  runtest) what='The dune tests failed. To run them' ;;
  minimizer) what='The build of the minimizer failed. To run it' ;;
  *) usage ;;
esac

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
  local arguments places='' count
  # shellcheck disable=SC2016 # the reader's shell expands $PWD
  local quoted_pwd='"$PWD"'
  echo "$what again in a clean tree (see \"Reproducing a CI job locally\" in" \
    'HACKING.md for what else the job sets up):'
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
  # As in the job: the build is without BUILD_OCAMLPARAM, which is for
  # what the step compiles after it.
  echo 'make compiler'
  if [ "$target" = runtest ]; then
    exports CODEGEN_VARIANT BUILD_OCAMLPARAM OCAMLRUNPARAM
  else
    exports CODEGEN_VARIANT BUILD_OCAMLPARAM
  fi
  echo "make $target-no-rebuild"
  echo '```'
  if [ -n "$log" ] && [ -f "$log" ]; then
    # The first line of each error that dune reports, once: a place in
    # a file, on one line or on several. The jobs have CLICOLOR_FORCE set,
    # so dune writes it between escape sequences.
    places=$(sed -E $'s/\x1b\\[[0-9;]*[A-Za-z]//g' "$log" |
      grep -E '^File "[^"]+", lines? [0-9]+' | awk '!seen[$0]++') || true
  fi
  echo
  if [ -z "$places" ]; then
    echo 'No place of an error was found in the output of the step: see' \
      'that output.'
    return
  fi
  count=$(wc -l <<< "$places")
  echo 'Where dune reported errors (the output of the step has each of' \
    'them in full):'
  echo
  echo '```'
  head -n "$max_listed" <<< "$places"
  echo '```'
  if [ "$count" -gt "$max_listed" ]; then
    echo
    echo "Places not listed here: $((count - max_listed))."
  fi
}

summary | tee -a "${GITHUB_STEP_SUMMARY:-/dev/null}"
