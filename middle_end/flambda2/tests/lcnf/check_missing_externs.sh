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

# Compares the functions that Lean's library declares with
# [@[extern "name"]] with the functions that the Lean runtime defines. Lean
# code that calls a function that the runtime lacks does not work, so each
# such function must be listed in externs.missing beside this script. A
# listed function that the runtime now defines, or that Lean no longer
# declares, is also reported.
#
# The declarations are those of the modules that Init and Std import in the
# toolchain of LEAN. A function under whose name a Lean declaration is
# exported ([@[export name]]) is defined by that declaration, and is not
# missing. The functions of the runtime are read from its compiled
# interface. Finding fewer than 500 declared functions (there are about 770)
# is reported too. This prevents a change in Lean's attributes from making
# the check vacuous. The exit status is 0 if there is nothing to report.
#
# WORK_DIR/coverage/missing_externs.txt lists each function that the runtime
# lacks, with the module that declares it and the declaration.
#
# Usage: check_missing_externs.sh WORK_DIR
#
# Environment: OCAMLOPT and LEAN, as for run.sh.

set -eu -o pipefail

if [ $# -ne 1 ]; then
  echo "usage: $0 WORK_DIR" >&2
  exit 2
fi
work=$1
here=$(cd "$(dirname "$0")" && pwd)
ocamlopt=${OCAMLOPT:-ocamlopt -I +unix -I +lean_runtime}
lean=${LEAN:-lean}

mkdir -p "$work/coverage"
cd "$work/coverage"
echo 'include Lean_runtime' > lean_runtime_interface.ml
$ocamlopt -i lean_runtime_interface.ml > lean_runtime_interface.txt

# Prints "extern FUNCTION MODULE DECLARATION" for each declaration with a C
# function, and "export NAME" for each exported declaration.
cat > Externnames.lean <<'END'
import Lean
open Lean
def main : IO Unit := do
  initSearchPath (← getBuildDir)
  let env ← importModules #[{ module := `Init }, { module := `Std }] {}
    (loadExts := false)
  for idx in [0:env.header.moduleNames.size] do
    let module := env.header.moduleNames[idx]!
    for (declaration, data) in externAttr.ext.getModuleEntries env idx do
      if let some (.standard _ function) := getExternEntryFor data `c then
        IO.println
          s!"extern {function} {module} {privateToUserName declaration}"
    for (_, name) in exportAttr.ext.getModuleEntries env idx do
      IO.println s!"export {name.toString (escape := false)}"
END
"$lean" --run Externnames.lean > extern_names.txt

perl - lean_runtime_interface.txt extern_names.txt "$here/externs.missing" \
  <<'END_OF_PERL'
use strict;
use warnings;

my ($interface, $names, $list) = @ARGV;

my %runtime;
{
  local $/;
  open my $in, '<', $interface or die "$interface: $!";
  my $text = <$in>;
  $runtime{$1} = 1 while $text =~ /^val (\S+) :/gm;
}

# The declaration given for each function is the first in the order of the
# modules and of their names.
my (%declared, %exported);
open my $in, '<', $names or die "$names: $!";
while (<$in>) {
  if (/^extern (\S+) (.*)$/) {
    $declared{$1} = $2 if !exists $declared{$1} || $2 lt $declared{$1};
  } elsif (/^export (\S+)$/) {
    $exported{$1} = 1;
  }
}
close $in;

my %listed;
open $in, '<', $list or die "$list: $!";
while (<$in>) {
  $listed{$1} = 1 if /^(\w+)/;
}
close $in;

my @missing =
  grep { !$runtime{$_} && !$exported{$_} } sort keys %declared;
open my $out, '>', 'missing_externs.txt' or die "missing_externs.txt: $!";
print $out "$_ $declared{$_}\n" for @missing;
close $out or die "missing_externs.txt: $!";

my @problems;
for my $name (grep { !$listed{$_} } @missing) {
  my ($module, $declaration) = split ' ', $declared{$name};
  push @problems, "MISSING $name: declared by $declaration in $module; "
    . "implement it, or add it to externs.missing\n";
}
my %missing = map { $_ => 1 } @missing;
for my $name (grep { !$missing{$_} } sort keys %listed) {
  my $reason =
    $runtime{$name} ? 'the runtime defines it'
    : $exported{$name} ? 'a Lean declaration is exported under this name'
    : 'no module declares it';
  push @problems, "NOT MISSING $name: $reason; remove it from "
    . "externs.missing\n";
}

printf "%d functions declared by Lean's library, of which the runtime "
  . "lacks %d\n", scalar keys %declared, scalar @missing;
push @problems, sprintf "TOO FEW DECLARED: %d functions, fewer than 500; "
  . "has Lean's extern attribute changed?\n", scalar keys %declared
  if keys %declared < 500;
print for @problems;
exit(@problems ? 1 : 0);
END_OF_PERL
