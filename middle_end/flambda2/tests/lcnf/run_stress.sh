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

# Runs several times each the test programs whose behaviour depends on the
# garbage collector or on the scheduling of tasks and processes. The runs
# use settings of the OxCaml runtime that make collections far more frequent
# than usual. Each run must print the same output as Lean and exit with the
# same status. A run that is killed by a signal or times out fails,
# regardless of its output. The standard error of each run is checked as in
# run.sh.
#
# Usage: run_stress.sh WORK_DIR [TEST...]
# (WORK_DIR is the working directory of run.sh. Each program is first built
# and checked by run.sh. The program built by run.sh is then used, together
# with the expected output and exit status that run.sh recorded from Lean.
# TEST is a module name such as Tasks. The default is the tests that use
# tasks, promises, processes, object identities or shared arrays.)
#
# Environment:
#   LEAN_STRESS_RUNS      how many times each program runs with each setting
#                         (default 3)
#   LEAN_STRESS_SETTINGS  the values of OCAMLRUNPARAM to run with, separated
#                         by spaces (default: see below)
#   LEAN_TEST_TIMEOUT     time limit in seconds for each run (default 300)
#   and the variables of run.sh.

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

# s is the size of the minor heap in words. With a small minor heap, minor
# collections are very frequent and surviving objects are moved early. (If
# s is not given, the Lean runtime chooses a large minor heap.) O is the
# space overhead above which the major heap is compacted at the end of a
# major collection, which moves objects again. The heap is compacted only
# when it has several chunks. Xpool_min_chunk_size is the minimum size of a
# chunk in bytes.
#
# Adding o=1, the space overhead targeted by the major collector, makes
# major collections, and hence compactions, very frequent. The programs
# then run several times more slowly, so the default settings do not
# include it.
compacting=s=4k,O=0,Xpool_min_chunk_size=262144
# With Xmain_stack_size above Xfiber_stack_size (both in words), the tasks of
# the pool run on the stacks of their domains and not in fibers, as in a
# program whose main stack is larger than the default.
domain_stacks=s=512,Xmain_stack_size=2M,Xfiber_stack_size=1M
read -r -a settings \
  <<< "${LEAN_STRESS_SETTINGS-s=512 $compacting $domain_stacks}" || true
if [ ${#settings[@]} -eq 0 ]; then
  echo "LEAN_STRESS_SETTINGS must name at least one setting" >&2
  exit 2
fi

if [ $# -eq 0 ]; then
  # The tests that mention one of these names, and the tests of shared
  # arrays.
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
  # Always rebuilt, so that a program built by an earlier compiler is never
  # run.
  if ! bash "$here/run.sh" "$work" "$test" > "$test.stress.build" 2>&1
  then
    echo "  $test (build): run.sh $test failed; see $work/$test.stress.build"
    return 1
  fi
  # How the program ended under Lean. run.sh has just checked that the
  # compiled program ends in the same way with the default settings.
  expected=$(cat "$test.expected.status") || return 1
  for setting in "${settings[@]}"; do
    for ((run = 1; run <= runs; run++)); do
      # As in run.sh, the files of an earlier run are removed first, and each
      # step that must succeed is followed by [|| return 1].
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
