#!/usr/bin/env bash

# OxCaml
# Jane Street
#
# MIT License
#
# Copyright (c) 2026 Jane Street Group LLC
# opensource-contacts@janestreet.com
#
# Permission is hereby granted, free of charge, to any person obtaining a
# copy of this software and associated documentation files (the "Software"),
# to deal in the Software without restriction, including without limitation
# the rights to use, copy, modify, merge, publish, distribute, sublicense,
# and/or sell copies of the Software, and to permit persons to whom the
# Software is furnished to do so, subject to the following conditions:
#
# The above copyright notice and this permission notice shall be included
# in all copies or substantial portions of the Software.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
# IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
# FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
# THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
# LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
# FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
# DEALINGS IN THE SOFTWARE.

# Runs a program built from a file of Lean's repository as the tests of the
# Lean backend run it, with its standard error on its standard output. The
# command runs in the directory of the rules of a suite (see dune), under
# lean_test run, which limits its time.
#
# Usage: run_program.sh SUITE NAME UNIT
# (NAME is the name of a file of tests/SUITE of Lean's repository without
# [.lean], and UNIT.exe is the program. The directory pile is a copy of
# tests/SUITE, in which the program runs.)
#
# A compile test (SUITE is compile) runs as Lean's test suite runs it (see
# tests/util.sh and tests/compile/run_test.sh in Lean's repository): with the
# arguments, the environment and the stack limit that its [.init.sh] file
# sets. There are no arguments by default, and the stack limit is 8192 KB.
# The exit status that Lean's test suite expects (TEST_EXIT, by default 0) is
# written to UNIT.exit.
#
# A benchmark program (SUITE is compile_bench) runs with the arguments that
# Lean's test suite passes to it, on the largest stack that the system
# allows. OCAMLRUNPARAM is passed to the program (default:
# Xmain_stack_size=2000000000).

set -eu

if [ $# -ne 3 ]; then
  echo "usage: $0 SUITE NAME UNIT" >&2
  exit 2
fi
suite=$1
name=$2
unit=$3
cd pile

TEST_ARGS=()
case $suite in
  compile)
    TEST_EXIT=0
    if [ -f "$name.lean.init.sh" ]; then
      # shellcheck source=/dev/null
      . "./$name.lean.init.sh"
    fi
    ulimit -S -s "${TEST_STACK_SIZE:-8192}"
    echo "$TEST_EXIT" > "../$unit.exit"
    # Some programs run Lean, which Lean's test suite puts on the path.
    if command -v "${LEAN:-lean}" > /dev/null; then
      PATH=$(dirname "$(command -v "${LEAN:-lean}")"):$PATH
      export PATH
    fi ;;
  compile_bench)
    # The first TEST_ARGS of the [.init.sh] file of the benchmark.
    if [ -f "$name.lean.init.sh" ]; then
      read -r -a TEST_ARGS <<< "$(
        sed -n '/^TEST_ARGS=( *\(.*[^ ]\) *)$/{s//\1/p;q;}' \
          "$name.lean.init.sh")"
    fi
    # Lean's programs recurse deeply, and Lean runs them on a large stack.
    ulimit -s "$(ulimit -H -s)" 2> /dev/null || true
    OCAMLRUNPARAM=${OCAMLRUNPARAM:-Xmain_stack_size=2000000000}
    export OCAMLRUNPARAM ;;
  *)
    echo "$0: unknown suite $suite" >&2
    exit 2 ;;
esac
exec "../$unit.exe" ${TEST_ARGS[@]+"${TEST_ARGS[@]}"} 2>&1
