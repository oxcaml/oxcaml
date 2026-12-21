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


# Definitions shared by the scripts of this directory, which source this
# file.

# Some of the functions set variables that only the scripts use.
# shellcheck disable=SC2034

# read_settings
# Sets the variables of the settings that run.sh describes, from the
# environment: [ocamlopt] (an array, from OCAMLOPT), [lean] (from LEAN),
# [libs] (an array, from LEAN_TEST_LIBS) and [timeout] (from
# LEAN_TEST_TIMEOUT). Fails with an error message if the time-out is not a
# positive integer.
read_settings() {
  # With -d '', read takes every line, and fails at the end of its input.
  read -r -d '' -a ocamlopt \
    <<< "${OCAMLOPT:-ocamlopt -I +unix -I +lean_runtime}" || true
  lean=${LEAN:-lean}
  read -r -d '' -a libs <<< "${LEAN_TEST_LIBS:-}" || true
  timeout=${LEAN_TEST_TIMEOUT:-300}
  positive_integer LEAN_TEST_TIMEOUT "$timeout"
}

# logged WHAT LOG COMMAND [ARGUMENT...]
# Runs COMMAND with its standard output and error in the file LOG. If
# COMMAND fails, prints "  WHAT exited N, expected 0; see LOG" and fails.
logged() {
  local what=$1 log=$2 status=0
  shift 2
  "$@" > "$log" 2>&1 || status=$?
  if [ "$status" != 0 ]; then
    echo "  $what exited $status, expected 0; see $log"
    return 1
  fi
}

# test_inputs TEST
# Sets [input] to the file that the program of the test module TEST reads
# as its standard input, and [args] to its arguments, as run.sh describes.
# The caller declares both variables.
test_inputs() {
  local here arg
  here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
  input=/dev/null
  args=()
  if [ -f "$here/$1.stdin" ]; then input=$here/$1.stdin; fi
  if [ -f "$here/$1.args" ]; then
    while IFS= read -r arg; do args+=("$arg"); done < "$here/$1.args"
  fi
}

# runtime_interface DIR
# Writes to DIR/lean_runtime_interface.txt the interface of the module
# Lean_runtime, as ocamlopt -i prints it. [ocamlopt] is as read_settings
# sets it.
runtime_interface() {
  echo 'include Lean_runtime' > "$1/lean_runtime_interface.ml"
  "${ocamlopt[@]}" -i "$1/lean_runtime_interface.ml" \
    > "$1/lean_runtime_interface.txt"
}

# run_limited TIMEOUT REPORT COMMAND [ARGUMENT...]
# Runs COMMAND, with the redirections of the caller, for at most TIMEOUT
# seconds, and writes to the file REPORT how it ended: "exit N", "signal N",
# "timeout", or "not run: REASON" if it could not be started. (The exit
# status seen by the shell cannot distinguish a program that exits with 142
# from one stopped by an alarm, or a program that exits with 127 from one
# that was not found.) COMMAND runs in a new process group, every process of
# which is killed on a time-out. Fails only if the report cannot be written.
run_limited() {
  perl -e '
    use strict;
    use warnings;
    no warnings "exec";
    use POSIX ();
    my ($timeout, $report) = splice @ARGV, 0, 2;
    # Closed when the command starts, since Perl sets close-on-exec on pipes.
    # Written to if the command cannot be started.
    pipe(my $error_in, my $error_out) or die "pipe: $!";
    # The command runs in a new process group, which is killed as a whole on
    # a time-out. Processes started by the command, such as the members of a
    # pipeline, therefore do not outlive it.
    my $pid = fork();
    defined $pid or die "fork: $!";
    if ($pid == 0) {
      close $error_in;
      POSIX::setpgid(0, 0);
      exec { $ARGV[0] } @ARGV;
      print $error_out "$!";
      close $error_out;
      POSIX::_exit(127);
    }
    close $error_out;
    POSIX::setpgid($pid, $pid);
    my $error = do { local $/; <$error_in> };
    my $timed_out = 0;
    local $SIG{ALRM} = sub {
      $timed_out = 1;
      kill "KILL", -$pid or kill "KILL", $pid;
    };
    alarm $timeout;
    waitpid($pid, 0) == $pid or die "waitpid: $!";
    my $status = $?;
    alarm 0;
    open my $out, ">", $report or die "$report: $!";
    if ($error ne "") {
      print $out "not run: $error\n";
    } elsif ($timed_out) {
      print $out "timeout\n";
    } elsif ($status & 127) {
      printf $out "signal %d\n", $status & 127;
    } else {
      printf $out "exit %d\n", $status >> 8;
    }
    close $out or die "$report: $!";' "$@"
}

# describe_ending TIMEOUT ENDING
# Describes in words how a command ended, given the report of run_limited.
describe_ending() {
  case $2 in
    "exit "*) echo "exited ${2#exit }" ;;
    "signal "*) echo "died from signal ${2#signal }" ;;
    timeout) echo "timed out after $1 s" ;;
    *) echo "could not be run (${2#not run: })" ;;
  esac
}

# positive_integer NAME VALUE
# Fails with an error message unless VALUE, the value of the setting NAME,
# is a positive integer.
positive_integer() {
  case $2 in
    "" | *[!0-9]* | 0 | 0*)
      echo "$1 must be a positive integer; it is '$2'" >&2
      return 1 ;;
  esac
}

# test_modules PATTERN...
# Prints the test modules of this directory: those that define [results] or
# [main] (which may be unsafe). If PATTERNs are given, only the modules
# whose source matches one of these extended regular expressions are
# printed. Fails if there is no such module.
test_modules() {
  local here modules
  here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
  modules=$(cd "$here" && grep -l -e '^def results ' -e '^def main ' \
    -e '^unsafe def main ' -- *.lean)
  if [ $# -gt 0 ]; then
    modules=$(cd "$here" && grep -l -E "${@/#/-e}" -- $modules) || modules=
  fi
  if [ -z "$modules" ]; then
    echo "no test module in $here${1+ matches $*}" >&2
    return 1
  fi
  echo "$modules" | sed 's/\.lean$//'
}

# expected_file TEST STREAM
# Prints the name of the file of this directory that contains the expected
# output of TEST on STREAM (stdout or stderr), if there is one: the one for
# this system if it exists, and otherwise the one for every system.
expected_file() {
  local here name
  here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
  for name in "$1.$2.expected-$(uname -s)" "$1.$2.expected"; do
    if [ -f "$here/$name" ]; then
      echo "$name"
      return 0
    fi
  done
}

# normalise_stderr TEST FILE
# Prints FILE, the standard error of the program of test TEST, in the form
# used for comparison. The frames of a backtrace differ between the Lean
# and OxCaml runtimes, so each run of consecutive frames of either is
# replaced by the single line "(frames)". Whether a backtrace is printed
# is therefore still compared. The rule for TEST in stderr.normalise, if
# there is one, is then applied to the other lines.
normalise_stderr() {
  local here rule
  here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd) || return 1
  rule=$(awk -v name="$1" \
    '$1 == name { $1 = ""; sub(/^ */, ""); print; exit }' \
    "$here/stderr.normalise") || return 1
  perl -n -e '
    if (/^(?:Called from|Raised at|Re-raised at) /
        || /^Raised by primitive operation at /
        || /\(.*\) \[0x[0-9a-f]+\]$/
        || /^\d+ +.*\S +0x[0-9a-f]{16} .* \+ \d+$/) {
      print "(frames)\n" unless $frames++;
      next;
    }
    $frames = 0;
    '"$rule"';
    print;' "$2"
}
