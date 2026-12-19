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


# What the scripts of this directory share. They source this file.

# run_limited TIMEOUT REPORT COMMAND [ARGUMENT...]
# Runs COMMAND, with the redirections of the caller, for TIMEOUT seconds at
# most, and writes into the file REPORT how it ended: "exit N", "signal N",
# "timeout", or "not run: REASON" when it could not be started. (The exit
# status of the shell cannot tell a program that exits with 142 from one
# that an alarm stopped, nor one that exits with 127 from one that was not
# found.) A time-out kills every process of the process group of COMMAND,
# which is made for it. Fails only if it cannot report.
run_limited() {
  perl -e '
    use strict;
    use warnings;
    no warnings "exec";
    use POSIX ();
    my ($timeout, $report) = splice @ARGV, 0, 2;
    # Closed when the command starts, since Perl makes pipes close on exec;
    # written to if it cannot start.
    pipe(my $error_in, my $error_out) or die "pipe: $!";
    # The command runs in a process group of its own, which a time-out kills
    # whole: what the command started, such as the members of a pipeline,
    # does not outlive it.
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
# How a command ended, as run_limited reports it, in words.
describe_ending() {
  case $2 in
    "exit "*) echo "exited ${2#exit }" ;;
    "signal "*) echo "died from signal ${2#signal }" ;;
    timeout) echo "timed out after $1 s" ;;
    *) echo "could not be run (${2#not run: })" ;;
  esac
}

# positive_integer NAME VALUE
# Fails, saying why, unless VALUE (the value of the setting NAME) is a
# positive integer.
positive_integer() {
  case $2 in
    "" | *[!0-9]* | 0 | 0*)
      echo "$1 must be a positive integer; it is '$2'" >&2
      return 1 ;;
  esac
}

# test_modules PATTERN...
# The test modules of this directory, those that define [results] or
# [main] (which may be unsafe), that also match one of the extended regular expressions PATTERN
# (or all of them if there is none). Fails if there is none.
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

# normalise_stderr TEST FILE
# What the standard error FILE of the program of the test TEST must be:
# without the backtraces that Lean's and OxCaml's runtimes print (the lines
# "backtrace:" and the frames of either), and changed by the rule for TEST
# in stderr.normalise, if there is one.
normalise_stderr() {
  local here rule
  here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd) || return 1
  rule=$(awk -v name="$1" \
    '$1 == name { $1 = ""; sub(/^ */, ""); print; exit }' \
    "$here/stderr.normalise") || return 1
  perl -n -e '
    next if /^backtrace:$/
      || /^(?:Called from|Raised at|Re-raised at) /
      || /^Raised by primitive operation at /
      || /\(.*\) \[0x[0-9a-f]+\]$/;
    '"$rule"';
    print;' "$2"
}
