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
# fails whatever it printed. If there is a file NAME.stderr.expected, the
# standard error of each run must be what it holds.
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
runs=${LEAN_STRESS_RUNS:-3}
timeout=${LEAN_TEST_TIMEOUT:-300}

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
settings=${LEAN_STRESS_SETTINGS:-s=512 $compacting}

if [ $# -eq 0 ]; then
  # Those that mention one of these, and the tests of shared arrays.
  set -- $(cd "$here" && grep -l -e '^def results ' -e '^def main ' *.lean \
    | xargs grep -l -E -e 'Task|Promise|IO\.Process|ptrAddr|ptrEq' \
      -e 'ShareCommon|Runtime\.|Mutex|IO\.sleep|used again after' \
    | sed 's/\.lean$//')
fi

mkdir -p "$work"
cd "$work"
work=$PWD

# Runs a program for the time allowed at most, and says on descriptor 3
# how it ended: "exit N", "signal N" or "timeout". An exit status alone
# does not tell a program that exits with 142 from one that the alarm
# stopped.
ending() {
  perl -e '
    use POSIX ();
    my $timeout = shift;
    open(my $report, ">&=", 3) or die "descriptor 3: $!";
    my $pid = fork();
    defined $pid or die "fork: $!";
    if ($pid == 0) {
      POSIX::close(3);
      exec { $ARGV[0] } @ARGV or POSIX::_exit(127);
    }
    local $SIG{ALRM} = sub {
      kill "KILL", $pid;
      waitpid($pid, 0);
      print $report "timeout\n";
      exit 0;
    };
    alarm $timeout;
    waitpid($pid, 0);
    alarm 0;
    if ($? & 127) {
      printf $report "signal %d\n", $? & 127;
    } else {
      printf $report "exit %d\n", $? >> 8;
    }' "$timeout" "$@"
}

run_test() {
  local test=$1 input=/dev/null expected ending setting run arg
  local args=()
  if [ -f "$here/$test.stdin" ]; then input=$here/$test.stdin; fi
  if [ -f "$here/$test.args" ]; then
    while IFS= read -r arg; do args+=("$arg"); done < "$here/$test.args"
  fi
  # Always built again, so that a program left by an earlier compiler is
  # not what is run.
  if ! bash "$here/run.sh" "$work" "$test" > "$test.stress.build" 2>&1
  then
    echo "  $test fails as an ordinary test; see $work/$test.stress.build"
    return 1
  fi
  # What Lean exited with: run.sh has just checked that the program does
  # the same with the usual settings.
  expected="exit $(cat "$test.expected.status")"
  for setting in $settings; do
    for run in $(seq "$runs"); do
      ending=$(OCAMLRUNPARAM=$setting ending "./$test.exe" \
        ${args[@]+"${args[@]}"} 3>&1 < "$input" \
        > "$test.stress.out" 2> "$test.stress.err")
      if [ "$ending" != "$expected" ]; then
        echo "  $test ends with '$ending' instead of '$expected' in run" \
          "$run with OCAMLRUNPARAM=$setting; see $work/$test.stress.err"
        return 1
      fi
      if ! cmp -s "$test.expected" "$test.stress.out"; then
        echo "  $test prints something else than Lean in run $run with" \
          "OCAMLRUNPARAM=$setting; see $work/$test.stress.out"
        return 1
      fi
      if [ -f "$here/$test.stderr.expected" ] \
          && ! cmp -s "$here/$test.stderr.expected" "$test.stress.err"
      then
        echo "  $test prints something else than expected on standard" \
          "error in run $run with OCAMLRUNPARAM=$setting; see" \
          "$work/$test.stress.err"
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
