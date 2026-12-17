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

# Runs the test programs that depend on the collector or on how tasks and
# processes are scheduled several times over, with settings of the OxCaml
# runtime that make collections far more frequent than usual, and checks
# that each run prints what Lean printed and exits with the status that
# Lean exited with. A run that a signal ends, or that runs out of time,
# fails whatever it printed. The standard error of each run must be what
# run.sh requires.
#
# Usage: run_stress.sh WORK_DIR [TEST...]
# (WORK_DIR is that of run.sh: each program is built and checked by run.sh
# first, whose program and what it has from Lean, the expected output and
# exit status, are then used. TEST is a module name such as Tasks,
# defaulting to the tests that use tasks, promises, processes, object
# identities or shared arrays)
#
# Environment:
#   LEAN_STRESS_RUNS      how many times each program runs with each setting
#                         (default 3)
#   LEAN_STRESS_SETTINGS  the values of OCAMLRUNPARAM to run with, separated
#                         by spaces (default: see below)
#   LEAN_TEST_TIMEOUT     seconds allowed to each run (default 300)
#   and those of run.sh.

set -eu -o pipefail

if [ $# -lt 1 ]; then
  echo "usage: $0 WORK_DIR [TEST...]" >&2
  exit 2
fi
work=$1
shift
here=$(cd "$(dirname "$0")" && pwd)
. "$here/common.sh"
runs=${LEAN_STRESS_RUNS:-3}
timeout=${LEAN_TEST_TIMEOUT:-300}
positive_integer LEAN_STRESS_RUNS "$runs" || exit 2
positive_integer LEAN_TEST_TIMEOUT "$timeout" || exit 2

# s is the size of the minor heap in words: with a small one, minor
# collections are constant and what survives them moves early. (Unless it is
# given, the Lean runtime chooses a large one.) O is the space overhead
# above which the major heap is compacted at the end of a major collection,
# which moves objects again; it is only compacted when it has several
# chunks, whose least size Xpool_min_chunk_size gives in bytes.
#
# Adding o=1, the space overhead that the major collector aims for, makes
# major collections, and so compactions, constant. The tests of object
# identities (Identity, Taskidentity, Deepcopy) do not end then: the table
# of identities is filed again from the start whenever the heap is
# compacted meanwhile.
compacting=s=4k,O=0,Xpool_min_chunk_size=262144
read -r -a settings <<< "${LEAN_STRESS_SETTINGS-s=512 $compacting}" || true
if [ ${#settings[@]} -eq 0 ]; then
  echo "LEAN_STRESS_SETTINGS must name at least one setting" >&2
  exit 2
fi

if [ $# -eq 0 ]; then
  # Those that mention one of these, and the tests of shared arrays.
  modules=$(test_modules 'Task|Promise|IO\.Process|ptrAddr|ptrEq' \
    'ShareCommon|Runtime\.|Mutex|IO\.sleep|used again after') || exit 2
  set -- $modules
fi

mkdir -p "$work"
cd "$work"
work=$PWD

run_test() {
  local test=$1 input=/dev/null expected ending setting run arg stream
  local args=()
  if [ -f "$here/$test.stdin" ]; then input=$here/$test.stdin; fi
  if [ -f "$here/$test.args" ]; then
    while IFS= read -r arg; do args+=("$arg"); done < "$here/$test.args"
  fi
  # Always built again, so that a program left by an earlier compiler is
  # not what is run.
  if ! bash "$here/run.sh" "$work" "$test" > "$test.stress.build" 2>&1
  then
    echo "  $test (build): run.sh $test failed; see $work/$test.stress.build"
    return 1
  fi
  # How Lean ended: run.sh has just checked that the program does the same
  # with the usual settings.
  expected=$(cat "$test.expected.status") || return 1
  for setting in "${settings[@]}"; do
    for ((run = 1; run <= runs; run++)); do
      # As in run.sh: nothing of an earlier run is taken for this one, and
      # each step that has to succeed is followed by [|| return 1].
      rm -f "$test.stress.ending" "$test.stress.out" "$test.stress.err" \
        "$test.stress.diff" "$test.stress.err.normalised" || return 1
      OCAMLRUNPARAM=$setting run_limited "$timeout" "$test.stress.ending" \
        "./$test.exe" ${args[@]+"${args[@]}"} < "$input" \
        > "$test.stress.out" 2> "$test.stress.err" || return 1
      ending=$(cat "$test.stress.ending") || return 1
      if [ "$ending" != "$expected" ]; then
        echo "  $test run $run, OCAMLRUNPARAM=$setting: ./$test.exe" \
          "$(describe_ending "$timeout" "$ending"), expected $expected;" \
          "see $work/$test.stress.err"
        return 1
      fi
      if ! diff "$test.expected" "$test.stress.out" > "$test.stress.diff"
      then
        echo "  $test run $run, OCAMLRUNPARAM=$setting: standard output" \
          "differs from Lean's; see $work/$test.stress.diff"
        return 1
      fi
      normalise_stderr "$test" "$test.stress.err" \
        > "$test.stress.err.normalised" || return 1
      if ! diff "$test.stderr.wanted" "$test.stress.err.normalised" \
          > "$test.stress.diff"
      then
        echo "  $test run $run, OCAMLRUNPARAM=$setting: standard error" \
          "differs from what run.sh expects; see $work/$test.stress.diff"
        return 1
      fi
    done
  done
}

failed=0
for test in "$@"; do
  start=$(date +%s)
  if run_test "$test"; then
    echo "PASS $test ($(($(date +%s) - start))s)"
  else
    echo "FAIL $test"
    failed=1
  fi
done
exit $failed
