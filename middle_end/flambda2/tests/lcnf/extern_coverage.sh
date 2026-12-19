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

# Reports which functions of the Lean runtime the test programs can reach,
# using the LCNF files that a run of the tests leaves in WORK_DIR/_lean.
#
# The functions considered are those of the [Lean_runtime] module that the
# compiler looks up by a name given in a Lean declaration
# ([@[extern "lean_..."]]). Each falls into one of four classes:
#   - called by a declaration of a test module;
#   - not called directly, but reachable from a declaration of a test module
#     through the code of Lean's library;
#   - declared by a module in WORK_DIR/_lean, but unreachable from the test
#     modules;
#   - declared by no module in WORK_DIR/_lean.
# The last three classes are listed by area. Reachability is computed on the
# static call graph, so a reachable function need not be called by any
# test. A declaration is identified by its unit and its name. A declaration
# imported by a unit is traced to the unit named in the LCNF file of the
# importing unit.
#
# Usage: extern_coverage.sh WORK_DIR [MODULE...]
# (MODULE is the OxCaml unit name of a test module compiled in WORK_DIR,
# such as Strings. The default is every module that is not one of Lean's
# own.)
#
# Environment: OCAMLOPT, as for run.sh. It is used to print the interface of
# the runtime.

set -eu -o pipefail

if [ $# -lt 1 ]; then
  echo "usage: $0 WORK_DIR [MODULE...]" >&2
  exit 2
fi
here=$(cd "$(dirname "$0")" && pwd)
work=$1
shift
ocamlopt=${OCAMLOPT:-ocamlopt -I +unix -I +lean_runtime}

cd "$work"
if [ $# -eq 0 ]; then
  for file in _lean/*.user; do
    if [ -f "$file" ]; then set -- "$@" "$(basename "$file" .user)"; fi
  done
  if [ $# -eq 0 ]; then
    echo "no test module is compiled in $work/_lean; run run.sh first" >&2
    exit 2
  fi
fi

mkdir -p coverage
echo 'include Lean_runtime' > coverage/lean_runtime_interface.ml
$ocamlopt -i coverage/lean_runtime_interface.ml \
  > coverage/lean_runtime_interface.txt

# The runtime helpers, which the translator calls itself rather than through
# a Lean declaration.
helpers=$(sed -n 's/.*runtime_helper_call t "\([a-z0-9_]*\)".*/\1/p' \
  "$here"/../../from_lcnf/*.ml 2> /dev/null | sort -u | tr '\n' ' ')

perl - coverage/lean_runtime_interface.txt "$helpers" "$@" <<'END_OF_PERL'
use strict;
use warnings;

my ($interface, $helpers, @tests) = @ARGV;
my %helper = map { $_ => 1 } split ' ', $helpers;
my %test = map { $_ => 1 } @tests;

# The functions of the runtime that Lean code can name.
my $math = join '|', qw(acos acosh asin asinh atan atan2 atanh cbrt ceil
  cos cosh exp exp2 fabs floor fma log log10 log1p log2 pow round sin sinh
  sqrt tan tanh);
my %runtime;
{
  local $/;
  open my $in, '<', $interface or die "$interface: $!";
  my $text = <$in>;
  while ($text =~ /^val (\S+) :(.*?)(?=^\S|\z)/gms) {
    my ($name, $type) = ($1, $2);
    next unless $name =~ /^lean_/ || $name =~ /^(?:$math)f?$/;
    $runtime{$name} = 1 if $type =~ /->/ && !$helper{$name};
  }
}

# The declarations, each known as "UNIT NAME": the names that the code of
# each refers to (declarations of the same unit), the C names of those that
# are external, and the unit of those that are imported.
my (%refs, %c_name, %imported_from, %of_test, %declared, %read);
my $string = qr/"(?:[^"\\]|\\.)*"/;
for my $file (glob '_lean/*.lcnf') {
  my ($module) = $file =~ m{([^/]*)\.lcnf$};
  local $/;
  open my $in, '<', $file or die "$file: $!";
  my $text = <$in>;
  # A file that is cut short, or is not an LCNF file, would give a part of
  # the graph.
  die "$file: not an LCNF file\n" unless $text =~ /\A\(lcnf \d+ $string\)/;
  my $depth = 0;
  for my $paren ($text =~ /$string(*SKIP)(*FAIL)|[()]/g) {
    $depth += $paren eq '(' ? 1 : -1;
    die "$file: a \")\" closes no list\n" if $depth < 0;
  }
  die "$file: $depth lists are not closed; is the file cut short?\n"
    if $depth;
  $read{$module} = 1;
  my $decl;
  while ($text =~ /$string|\((decl|fap|pap|extern|init|import)\s+($string)/g)
  {
    next unless defined $1;
    my ($form, $name) = ($1, $2);
    if ($form eq 'decl') {
      $decl = "$module $name";
      $of_test{$decl} = 1 if $test{$module};
    } elsif (!defined $decl) {
      die "$file: a ($form ...) before the first declaration\n";
    } elsif ($form eq 'extern') {
      $c_name{$decl} = substr $name, 1, -1;
      $declared{$c_name{$decl}} = 1;
    } elsif ($form eq 'import') {
      $imported_from{$decl} = substr $name, 1, -1;
    } else {
      $refs{$decl}{$name} = 1;
    }
  }
}
for my $module (@tests) {
  die "$module: _lean/$module.lcnf not found\n" unless $read{$module};
}

# The declaration that the name NAME in the unit MODULE stands for.
sub resolve {
  my ($module, $name) = @_;
  my $decl = "$module $name";
  my $unit = $imported_from{$decl};
  return defined $unit ? "$unit $name" : $decl;
}

my (%direct, %reached, %seen);
my @queue = keys %of_test;
for my $decl (@queue) {
  my ($module) = split ' ', $decl;
  for my $name (keys %{ $refs{$decl} }) {
    my $c = $c_name{ resolve($module, $name) };
    $direct{$c} = 1 if defined $c;
  }
}
while (defined(my $decl = shift @queue)) {
  next if $seen{$decl}++;
  my $c = $c_name{$decl};
  $reached{$c} = 1 if defined $c;
  my ($module) = split ' ', $decl;
  push @queue, map { resolve($module, $_) } keys %{ $refs{$decl} || {} };
}

my @areas = (
  [ 'Scalar arrays', qr/^lean_(?:byte_array|float_array|sarray)_
      |^lean_(?:mk_empty|copy)_(?:byte|float)_array/x ],
  [ 'Fixed-width integers', qr/^lean_(?:u?int(?:8|16|32|64)|[ui]size|bool)_/ ],
  [ 'Floats', qr/^lean_float(?:32)?_|^(?!lean_)/ ],
  [ 'Nat and Int', qr/^lean_(?:nat|int|big)_|_to_nat$|^lean_decode_/ ],
  [ 'Strings', qr/^lean_(?:string|substring|slice|char)_|_string$/ ],
  [ 'Arrays', qr/^lean_(?:array_|mk_array|mk_empty_array|copy_array)/ ],
  [ 'Tasks', qr/^lean_(?:task_|io_promise_|io_\w*task|io_cancel
      |io_check_canceled|io_wait|init_task|finalize_task
      |io_get_num_heartbeats|io_\w*heartbeats)/x ],
  [ 'Processes', qr/^lean_io_process_|^lean_io_(?:exit|getenv|app_path)/ ],
  [ 'Files and streams', qr/^lean_io_prim_|^lean_get_std|^lean_io_get_std
      |^lean_io_set_std|^lean_chmod|^lean_io_(?:read_dir|remove|rename
      |metadata|symlink|hard_link|realpath|create|current_dir)/x ],
  [ 'Other IO', qr/^lean_io_|^lean_st_|^lean_dbg_/ ],
  [ 'Expressions, levels and names', qr/^lean_(?:expr|level|name)_
      |^lean_instantiate/x ],
  [ 'Other', qr// ],
);

sub area {
  my ($name) = @_;
  for my $area (@areas) { return $area->[0] if $name =~ $area->[1]; }
}

my (@direct, @indirect, @unreached, @undeclared);
for my $name (sort keys %runtime) {
  if ($direct{$name}) { push @direct, $name }
  elsif ($reached{$name}) { push @indirect, $name }
  elsif ($declared{$name}) { push @unreached, $name }
  else { push @undeclared, $name }
}

sub by_area {
  my ($title, @names) = @_;
  printf "\n%s (%d):\n", $title, scalar @names;
  my %in;
  push @{ $in{area($_)} }, $_ for @names;
  for my $area (map { $_->[0] } @areas) {
    my $names = $in{$area} or next;
    printf "  %s (%d):\n", $area, scalar @$names;
    my $line = '';
    for my $name (@$names) {
      if (length($line) + length($name) > 72) {
        print "   $line\n";
        $line = '';
      }
      $line .= " $name";
    }
    print "   $line\n";
  }
}

printf "Test modules: %d\n", scalar @tests;
printf "Functions of the runtime that Lean code can name: %d\n",
  scalar keys %runtime;
printf "  called from a test module:            %4d\n", scalar @direct;
printf "  reached only through Lean's library:  %4d\n", scalar @indirect;
printf "  declared, and not reached:            %4d\n", scalar @unreached;
printf "  declared by no module:                %4d\n", scalar @undeclared;
by_area('Reached only through Lean\'s library', @indirect);
by_area('Declared, and not reached', @unreached);
by_area('Declared by no module', @undeclared);
END_OF_PERL
