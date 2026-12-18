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

# Checks each function of the Lean runtime against the Lean declarations
# that name it ([@[extern "lean_..."]]), which the compiler trusts. The
# check covers the number of arguments and the representation of each
# argument and of the result.
#
# The declarations are those in the LCNF files that a run of the tests
# leaves in WORK_DIR/_lean. The types of the functions of the runtime are
# read from its compiled interface. The compiler passes to a function of the
# runtime the parameters that are neither erased nor void, or a unit value
# if there are none, with
#   UInt8, UInt16, UInt32 (and Bool, Char)  as  int#
#   UInt64                                  as  int64#
#   USize                                   as  nativeint#
#   Float                                   as  float#
#   Float32                                 as  float32#
# and anything else as a value. The result is represented in the same way.
#
# Known mismatches are listed, with a diagnosis, in
# extern_signatures.known_mismatches beside this script. They are reported
# separately, and a known mismatch that no longer occurs is also reported.
# Every function of the runtime that Lean code can name (the functions named
# lean_..., and those of C's maths library) must be checked, unless it is
# listed in extern_signatures.unchecked. A function that is checked must not
# be listed there. Checking fewer functions than LEAN_EXTERN_SIGNATURES_MIN
# (default 500; a run of all the tests checks about 675) is also reported.
# This prevents a change in the format of the LCNF files or of the interface
# from making the check vacuous. The exit status is 0 if there is nothing to
# report apart from the known mismatches.
#
# Usage: check_extern_signatures.sh WORK_DIR
#
# Environment: OCAMLOPT, as for run.sh. It is used to print the interface of
# the runtime. LEAN_EXTERN_SIGNATURES_MIN, as described above.

set -eu -o pipefail

if [ $# -ne 1 ]; then
  echo "usage: $0 WORK_DIR" >&2
  exit 2
fi
work=$1
here=$(cd "$(dirname "$0")" && pwd)
ocamlopt=${OCAMLOPT:-ocamlopt -I +unix -I +lean_runtime}
minimum=${LEAN_EXTERN_SIGNATURES_MIN:-500}

cd "$work"
mkdir -p coverage
echo 'include Lean_runtime' > coverage/lean_runtime_interface.ml
$ocamlopt -i coverage/lean_runtime_interface.ml \
  > coverage/lean_runtime_interface.txt

perl - coverage/lean_runtime_interface.txt \
  "$here/extern_signatures.known_mismatches" \
  "$here/extern_signatures.unchecked" "$minimum" <<'END_OF_PERL'
use strict;
use warnings;

my ($interface, $known_mismatches, $unchecked, $minimum) = @ARGV;

# The functions that a file lists, with the reason given for each.
sub listed {
  my ($file) = @_;
  my %listed;
  open my $in, '<', $file or die "$file: $!";
  while (<$in>) {
    $listed{$1} = $2 if /^(\w+)\s+(.*)$/;
  }
  return %listed;
}
my %known = listed($known_mismatches);
my %unchecked = listed($unchecked);

my %unboxed = (
  'int#' => 'int#',
  'int64#' => 'int64#', 'int64_u' => 'int64#',
  'nativeint#' => 'nativeint#', 'nativeint_u' => 'nativeint#',
  'float#' => 'float#', 'float_u' => 'float#',
  'float32#' => 'float32#', 'float32_u' => 'float32#',
);
my %of_lean = (
  UInt8 => 'int#', UInt16 => 'int#', UInt32 => 'int#', UInt64 => 'int64#',
  USize => 'nativeint#', Float => 'float#', Float32 => 'float32#',
);

# The pieces of a type between its arrows, outside parentheses.
sub split_arrows {
  my ($type) = @_;
  my ($depth, $piece, @pieces) = (0, '');
  for my $token ($type =~ /->|[()]|[^-()]+|-/g) {
    $depth++ if $token eq '(';
    $depth-- if $token eq ')';
    if ($token eq '->' && $depth == 0) {
      push @pieces, $piece;
      $piece = '';
    } else {
      $piece .= $token;
    }
  }
  return (@pieces, $piece);
}

my (%alias, %runtime);
{
  local $/;
  open my $in, '<', $interface or die "$interface: $!";
  my $text = <$in>;
  $alias{$1} = $2 while $text =~ /^type (\S+) = ([^\n=]*)$/gm;
  $runtime{$1} = $2 while $text =~ /^val (\S+) :(.*?)(?=^\S|\z)/gms;
}

# How a value of an OxCaml type is represented: one of the unboxed
# representations above, [value], or the type itself for another unboxed
# type.
sub representation {
  my ($type) = @_;
  $type =~ s/\s+@.*//s;
  $type =~ s/^\s+|\s+$//g;
  $type =~ s/^\((.*)\)$/$1/s if $type !~ /->/;
  for (1 .. 10) { $type = $alias{$type} if exists $alias{$type}; }
  return $unboxed{$type} if exists $unboxed{$type};
  return $type if $type =~ /^\S*#$|^\S*_u$/;
  return 'value';
}

my $string = qr/"(?:[^"\\]|\\.)*"/;
my $decl = qr/\(decl\s+($string)\s+\S+\s+
  \(((?:\s*\(\d+\s+$string\s+$string\))*)\s*\)\s+"(\w+)"\s+
  \((?:noloc|loc\s+$string[^)]*)\)\s+\S+\s+\(extern\s+"([^"]*)"\)\)/x;

my (%seen, %checked, %mismatched, @problems);
for my $file (glob '_lean/*.lcnf') {
  local $/;
  open my $in, '<', $file or die "$file: $!";
  my $text = <$in>;
  my ($line, $counted) = (1, 0);
  while ($text =~ /$decl/g) {
    my ($name, $params, $result, $c_name) = ($1, $2, $3, $4);
    $line += substr($text, $counted, $-[0] - $counted) =~ tr/\n//;
    $counted = $-[0];
    my $type = $runtime{$c_name} or next;
    my @lean = map { $of_lean{$_} // 'value' }
      grep { $_ ne 'lcErased' && $_ ne 'lcVoid' }
      $params =~ /"(\w+)"\)/g;
    @lean = ('value') if !@lean;
    my $lean = join ' -> ', @lean, $of_lean{$result} // 'value';
    next if $seen{"$c_name: $lean"}++;
    $checked{$c_name} = 1;
    my $oxcaml = join ' -> ', map { representation($_) } split_arrows($type);
    next if $oxcaml eq $lean;
    $type =~ s/\s+/ /g;
    $mismatched{$c_name} = 1;
    my $problem =
      "$file:$line: extern $name ($c_name)\n  is called as\n    $lean\n"
      . "  the runtime has\n   $type\n";
    if (exists $known{$c_name}) {
      print "KNOWN MISMATCH $problem  ($known{$c_name})\n";
    } else {
      push @problems, "MISMATCH $problem";
    }
  }
}

for my $c_name (sort keys %known) {
  push @problems, "UNEXPECTED MATCH $c_name (known mismatch: "
    . "$known{$c_name})\n"
    if $checked{$c_name} && !$mismatched{$c_name};
}

my $math = join '|', qw(acos acosh asin asinh atan atan2 atanh cbrt ceil
  cos cosh exp exp2 fabs floor fma log log10 log1p log2 pow round sin sinh
  sqrt tan tanh);
for my $c_name (sort keys %runtime) {
  next unless $c_name =~ /^lean_|^(?:$math)f?$/ && $runtime{$c_name} =~ /->/;
  if ($checked{$c_name} && exists $unchecked{$c_name}) {
    push @problems, "CHECKED $c_name, listed in extern_signatures.unchecked "
      . "($unchecked{$c_name})\n";
  } elsif (!$checked{$c_name} && !exists $unchecked{$c_name}) {
    push @problems, "NOT CHECKED $c_name: no LCNF file declares it, and it "
      . "is not listed in extern_signatures.unchecked\n";
  }
}

printf "%d signatures of %d functions of the runtime checked\n",
  scalar keys %seen, scalar keys %checked;
push @problems, sprintf "TOO FEW CHECKED: %d functions, fewer than %d; "
  . "has the format of the LCNF files or of the interface changed?\n",
  scalar keys %checked, $minimum
  if keys %checked < $minimum;
print for sort @problems;
exit(@problems ? 1 : 0);
END_OF_PERL
