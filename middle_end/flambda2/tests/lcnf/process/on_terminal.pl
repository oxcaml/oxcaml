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

# Runs a command with a terminal as its standard input. The terminal receives
# a line without a newline and then the end of the input twice (Ctrl-D), and
# more input a second later. The script exits with the status of the command.
# The terminal is created with IO::Pty.

use strict;
use IO::Pty;
my $pty = IO::Pty->new or die $!;
my $terminal = $pty->slave;
my $pid = fork() // die $!;
if (!$pid) {
  open(STDIN, '<&', $terminal) or die $!;
  close $pty;
  exec @ARGV or die $!;
}
close $terminal;
$pty->close_slave;
syswrite($pty, "abc\x04\x04") == 5 or die $!;
# What a getLine that waits for more after the end of the input gets.
sleep 1;
syswrite($pty, "def\n");
waitpid $pid, 0;
exit($? >> 8);
