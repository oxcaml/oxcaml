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
# Sets the variables of the settings of the scripts, from the environment:
#   [ocamlopt]  an array, from OCAMLOPT: the compiler, with any options that
#               it needs to find the unix and lean_runtime libraries and the
#               exporter (default: ocamlopt -I +unix -I +lean_runtime, for
#               an installed compiler)
#   [lean]      from LEAN: the Lean executable (default: lean)
#   [libs]      an array, from LEAN_TEST_LIBS: libraries to link, placed
#               before the object files of a program (default: none; the
#               driver adds the libraries that Lean code needs)
#   [timeout]   from LEAN_TEST_TIMEOUT: the time limit in seconds for each
#               run of a program (default: 300)
# Fails with an error message if the time limit is not a positive integer.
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
