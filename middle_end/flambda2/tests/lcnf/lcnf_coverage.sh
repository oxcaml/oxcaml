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

# Reports which constructs of LCNF, and which of the cases that the
# translation to Flambda distinguishes for them, occur in the test modules.
# The report is computed from the LCNF files that a run of the tests leaves
# in WORK_DIR/_lean.
#
# The report has two lists. The first counts the atoms of the files (the
# heads of the forms, the attributes and the types) and compares them with
# the atoms named by the reader (lcnf.ml). The second counts cases of the
# translation (lcnf_to_flambda.ml, lcnf_calls.ml, lcnf_match.ml,
# lcnf_unit.ml), which this script recognises in the same way as the
# translation: by the target of a call, the shape of a constructor or of a
# match, the type of a parameter, among other properties. This script must
# be kept in step with those files manually. Each line gives the number of
# occurrences and the number of test modules that contain at least one. The
# cases that no test module reaches are listed last.
#
# Usage: lcnf_coverage.sh WORK_DIR [MODULE...]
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

perl - coverage/lean_runtime_interface.txt \
  "$here/../../../../lean/lcnf/lcnf.ml" "$@" \
  <<'END_OF_PERL'
use strict;
use warnings;
no warnings 'recursion';

my ($interface, $reader, @tests) = @ARGV;

sub slurp {
  my ($file) = @_;
  local $/;
  open my $in, '<', $file or die "$file: $!";
  return scalar <$in>;
}

my %runtime;
{
  my $text = slurp($interface);
  $runtime{$1} = 1 while $text =~ /^val (\S+) :/gm;
}

# What the reader names: the atoms that it matches, as [Atom "x"] or as the
# head of a form in an arm [| "x", ...], and the types of its list
# [ty_names]. Finding none means that this no longer reads the reader.
my (%reader_atom, %reader_type);
{
  my $text = slurp($reader);
  $reader_atom{$1} = 1 while $text =~ /Atom "([^"]+)"/g;
  $reader_atom{$1} = 1 while $text =~ /^\s*\|\s*"([^"]+)",/mg;
  $reader_type{$1} = 1
    while $text =~ /^\s*\[?\s*"(\w+)", [A-Z]\w*\s*[;\]]/mg;
  die "$reader: no atoms or no types found; lcnf_coverage.sh no longer "
    . "reads the reader\n" unless %reader_atom && %reader_type;
}

my @types = qw(obj tobj tagged lcErased lcVoid UInt8 UInt16 UInt32 UInt64
  USize Float Float32);
my %scalar = map { $_ => 1 } qw(UInt8 UInt16 UInt32 UInt64 USize Float
  Float32);

# The cases of the translation, in the order in which they are printed.
my @cases;
my (%count, %modules, %atom_count, %atom_modules, %type_count);
my $module;

sub expect { push @cases, @_; }

sub hit {
  my ($case) = @_;
  $count{$case}++;
  $modules{$case}{$module} = 1;
}

my @callees = ('a function of the module', 'an imported function',
  'a function of the runtime', 'a C function');
my @closed = ('a closed term that is a literal or the like',
  'a closed term that is static data',
  'a closed term computed when first used');
my @constants = ('a constant of the module', 'an imported constant',
  @closed);
my @failing = ('an unsupported external', 'a missing declaration',
  'an unknown declaration');

expect(map { "declaration: $_" } 'function', 'computed constant',
  'closed term', 'closed term with parameters (unsupported)',
  'constant set by an initialiser', 'function set by an initialiser',
  'imported function', 'imported constant', 'function of the runtime',
  'C function', 'external constant', 'inline external', 'opaque external',
  'root', 'root with unboxed parameters or result', 'with a location',
  'without a location');
expect(map { "parameter of type $_" } @types);
expect(map { "result of type $_" } @types);
expect(map { "let of type $_" } @types);
expect(map { "join point parameter of type $_" } @types);
expect('join point without parameters');
expect(map { "constructor: $_" } 'immediate', 'block of values',
  'block with USize fields', 'block with other scalar fields',
  'block with only scalar fields');
expect(map { "scalar field of type $_" }
  grep { $scalar{$_} && $_ ne 'USize' } @types);
expect(map { "literal: $_" } 'small nat', 'big nat', 'str', 'u8', 'u16',
  'u32', 'u64', 'usize', 'bytes', 'f64', 'f32');
expect('erased value', 'erased argument', 'application of a closure',
  'plain object');
expect(map { "allocation: $_" } 'immediate constructor', 'block of values',
  'block with scalar fields', 'block with scalar fields, some not set',
  'block with boxing between the scalar fields', 'unknown constructor');
expect('scalar field set after the allocation',
  'scalar field set elsewhere (unsupported)');
expect(map { ("$_ naming the constructor", "$_ not naming it") }
  'oproj', 'uproj', 'sproj');
expect(map { "sproj of type $_" }
  grep { $scalar{$_} && $_ ne 'USize' } @types);
expect(map { "box of type $_" } grep { $scalar{$_} } @types);
expect(map { "unbox to type $_" } grep { $scalar{$_} } @types);
expect(map { "constructor index: $_" } 'of a type with constructors',
  'of an empty type', 'of an unknown type', 'of a scalar');
expect(map { ("call of $_", "tail call of $_") } @callees);
expect(map { "full application of $_" } @constants, @failing);
expect('full application with the wrong number of arguments');
expect(map { ("closure of $_", "partial application of $_") }
  'a function of the module', 'an imported function',
  'a function of the runtime');
expect(map { "partial application of $_" }
  'an imported function with unboxed parameters (unsupported)',
  'a function of the runtime with unboxed parameters (unsupported)',
  'a function of the runtime with erased parameters (unsupported)',
  'a C function (unsupported)', @constants, @failing);
expect(map { "match: $_" } 'on a scalar', 'on an object',
  'naming the type', 'not naming the type', 'with a default',
  'with one arm', 'on an unknown constructor (unsupported)',
  'with a default on an unknown type (unsupported)');
expect(map { "object told apart: $_" } 'immediate constructors only',
  'block constructors only', 'immediate and block constructors');
expect(map { "inline attribute: $_" } qw(default inline noinline
  macro_inline inline_if_reduce always_inline));
expect('unreachable code', 'initialisation order given',
  'missing declaration listed');

# Atoms are strings, Lean strings are references to strings, and lists are
# references to arrays. FILE is named in errors.
sub parse {
  my ($file, $text) = @_;
  my @stack = ([]);
  my $error = sub {
    my ($expected) = @_;
    my $offset = pos($text) // 0;
    my $found = $offset < length $text
      ? '"' . (substr($text, $offset, 20) =~ s/\n/\\n/gr) . '"' : 'the end';
    die "$file:$offset: expected $expected, found $found\n";
  };
  while ($text =~ /\G\s*(?:(\()|(\))|"((?:[^"\\]|\\.)*)"|([^\s()"]+))/gc) {
    if (defined $1) {
      push @stack, [];
    } elsif (defined $2) {
      if (@stack == 1) {
        pos($text) = $-[2];
        $error->('an atom, a string or "("');
      }
      my $list = pop @stack;
      push @{ $stack[-1] }, $list;
    } elsif (defined $3) {
      my $string = $3;
      push @{ $stack[-1] }, \$string;
    } else {
      my $atom = $4;
      push @{ $stack[-1] }, $atom;
      next if $atom =~ /^\d+$/;
      $atom_count{$atom}++;
      $atom_modules{$atom}{$module} = 1;
    }
  }
  $text =~ /\G\s*/gc;
  $error->(@stack > 1 ? 'an item or ")"' : 'an item or the end')
    if pos($text) != length $text || @stack > 1;
  return $stack[0];
}

sub string {
  my ($item) = @_;
  return ref $item eq 'SCALAR' ? $$item : '?';
}

sub type {
  my ($item) = @_;
  my $type = string($item);
  $type_count{$type}++;
  return $type;
}

sub is_form {
  my ($item, $head) = @_;
  return ref $item eq 'ARRAY' && @$item && !ref $item->[0]
    && $item->[0] eq $head;
}

# The declarations and constructors of the module being read.
my (%decl, %ctor, %ctors_of, %missing);

sub is_block {
  my ($ctor) = @_;
  return $ctor->{size} > 0 || $ctor->{usize} > 0 || $ctor->{ssize} > 0;
}

sub erased_arguments {
  hit('erased argument') for grep { !ref $_ && $_ eq 'erased' } @_;
}

sub passed {
  return grep { $_ ne 'lcVoid' && $_ ne 'lcErased' } @_;
}

sub boxed_only {
  my ($decl) = @_;
  return !grep { $scalar{$_} || $_ eq 'lcVoid' }
    @{ $decl->{params} }, $decl->{result};
}

sub small_nat {
  my ($digits) = @_;
  return length $digits < 19
    || (length $digits == 19 && $digits le '4611686018427387903');
}

# How a closed term is compiled, as Lcnf_globals.closed_term decides; a
# closed term that comes later in the file counts as computed.
sub closed_term {
  my ($decl) = @_;
  return $decl->{closed} if $decl->{closed};
  my ($k, %value, @values) = ($decl->{code});
  while (is_form($k, 'let') || is_form($k, 'uset') || is_form($k, 'sset')) {
    if (is_form($k, 'let')) {
      $value{ $k->[1] } = $k->[4];
      push @values, $k->[4];
    }
    $k = $k->[-1];
  }
  my $function = sub {
    my $callee = $decl{ string($_[0]) };
    return $callee && @{ $callee->{params} }
      && ($callee->{body} eq 'code'
        || ($callee->{body} eq 'import' && boxed_only($callee)));
  };
  my $atom = sub {
    my ($value) = @_;
    return 0 if ref $value ne 'ARRAY' || !@$value;
    my ($form, @rest) = @$value;
    return small_nat(string($rest[0])) if $form eq 'nat';
    return 1 if $form =~ /^(?:str|u8|u16|u32|u64|usize|f64|f32|erased)$/;
    return @rest == 1 && $function->($rest[0]) if $form eq 'pap';
    if ($form eq 'mk') {
      my $ctor = $ctor{ string($rest[0]) };
      return $ctor && !is_block($ctor);
    }
    return 0;
  };
  my $static = sub {
    my ($value) = @_;
    return 0 if ref $value ne 'ARRAY' || !@$value;
    my ($form, @rest) = @$value;
    return defined $ctor{ string($rest[0]) } if $form eq 'mk';
    return 1 if $form =~ /^(?:object|box|unbox)$/;
    if ($form eq 'fap' && @rest == 1) {
      my $callee = $decl{ string($rest[0]) };
      return $callee && $callee->{body} eq 'once' && $callee->{closed}
        && $callee->{closed} ne $closed[2];
    }
    return $atom->($value);
  };
  my $kind = $closed[2];
  if (is_form($k, 'ret')) {
    my $result = $value{ $k->[1] };
    $kind = $result && $atom->($result) ? $closed[0]
      : !(grep { !$static->($_) } @values) ? $closed[1] : $closed[2];
  }
  return $decl->{closed} = $kind;
}

# What a name refers to, as Lcnf_globals.make_global decides.
sub global {
  my ($name) = @_;
  my $decl = $decl{$name};
  if (!$decl) {
    return $missing{$name} ? 'a missing declaration'
      : 'an unknown declaration';
  }
  my $params = @{ $decl->{params} };
  my $body = $decl->{body};
  if ($body eq 'import') {
    return $params ? 'an imported function' : 'an imported constant';
  } elsif ($body eq 'code') {
    return $params ? 'a function of the module'
      : 'a constant of the module';
  } elsif ($body eq 'once') {
    return $params ? 'an unsupported external' : closed_term($decl);
  } elsif ($body eq 'init') {
    return $params ? 'an unsupported external'
      : 'a constant of the module';
  } elsif ($body eq 'extern' && $params) {
    return $runtime{ $decl->{c_name} } ? 'a function of the runtime'
      : 'a C function';
  }
  return 'an unsupported external';
}

sub application {
  my ($value, $is_tail) = @_;
  my ($form, $name, @args) = @$value;
  $name = string($name);
  my $global = global($name);
  my $decl = $decl{$name};
  erased_arguments(@args);
  if ($form eq 'fap') {
    if ($decl && @args != @{ $decl->{params} }) {
      hit('full application with the wrong number of arguments');
    } elsif (grep { $_ eq $global } @callees) {
      hit(($is_tail ? 'tail call of ' : 'call of ') . $global);
    } else {
      hit("full application of $global");
    }
    return;
  }
  my $unsupported = '';
  if ($global eq 'an imported function' && !boxed_only($decl)) {
    $unsupported = ' with unboxed parameters (unsupported)';
  } elsif ($global eq 'a function of the runtime') {
    if (!boxed_only($decl)) {
      $unsupported = ' with unboxed parameters (unsupported)';
    } elsif (grep { $_ eq 'lcErased' } @{ $decl->{params} }) {
      $unsupported = ' with erased parameters (unsupported)';
    }
  } elsif ($global eq 'a C function') {
    $unsupported = ' (unsupported)';
  }
  if (!$unsupported && !@args && grep { $_ eq $global } @callees) {
    hit("closure of $global");
  } else {
    hit("partial application of $global$unsupported");
  }
}

# Marks the instructions that set the scalar fields of a new block, as
# split_scalar_initialisation finds them.
my %initialising;

sub allocation {
  my ($var, $name, $k) = @_;
  my $ctor = $ctor{$name};
  if (!$ctor) {
    hit('allocation: unknown constructor');
  } elsif (!is_block($ctor)) {
    hit('allocation: immediate constructor');
  } elsif ($ctor->{usize} == 0 && $ctor->{ssize} == 0) {
    hit('allocation: block of values');
  } else {
    hit('allocation: block with scalar fields');
    my ($set, $lets, $between) = (0, 0, 0);
    while (1) {
      if ((is_form($k, 'uset') || is_form($k, 'sset')) && $k->[1] == $var) {
        $initialising{$k} = 1;
        $set++;
        $between = 1 if $lets;
        $k = $k->[-1];
      } elsif (is_form($k, 'let') && ref $k->[4] eq 'ARRAY'
          && $k->[4][0] =~ /^(?:nat|str|u8|u16|u32|u64|usize|bytes|f64|f32
            |box|unbox)$/x) {
        $lets++;
        $k = $k->[5];
      } else {
        last;
      }
    }
    hit('allocation: block with scalar fields, some not set')
      if $set < $ctor->{usize} + $ctor->{scalars};
    hit('allocation: block with boxing between the scalar fields')
      if $between;
  }
}

sub value {
  my ($binder_type, $var, $value, $k, $types) = @_;
  if (!ref $value || !@$value) {
    hit('unknown value');
    return;
  }
  my ($form, @rest) = @$value;
  if ($form eq 'nat') {
    hit(small_nat(string($rest[0])) ? 'literal: small nat'
      : 'literal: big nat');
  } elsif ($form =~ /^(?:str|u8|u16|u32|u64|usize|bytes|f64|f32)$/) {
    hit("literal: $form");
  } elsif ($form eq 'erased') {
    hit('erased value');
  } elsif ($form eq 'ap') {
    hit('application of a closure');
    erased_arguments(@rest);
  } elsif ($form eq 'mk') {
    erased_arguments(@rest);
    allocation($var, string($rest[0]), $k);
  } elsif ($form eq 'object') {
    hit('plain object');
  } elsif ($form =~ /^(?:oproj|uproj|sproj)$/) {
    my $named = ref $rest[-1] eq 'SCALAR';
    hit($form . ($named ? ' naming the constructor' : ' not naming it'));
    hit("sproj of type $binder_type") if $form eq 'sproj';
  } elsif ($form eq 'ctoridx') {
    my $ctors = $ctors_of{ string($rest[0]) };
    my $is_scalar = $scalar{ $types->{ $rest[1] } // '' };
    my $of = !$ctors ? 'of an unknown type'
      : !@$ctors ? 'of an empty type'
      : $is_scalar ? 'of a scalar' : 'of a type with constructors';
    hit("constructor index: $of");
    told_apart(@$ctors) if $ctors && !$is_scalar;
  } elsif ($form eq 'fap' || $form eq 'pap') {
    application($value, is_form($k, 'ret') && $k->[1] == $var);
  } elsif ($form eq 'box') {
    hit('box of type ' . string($rest[0]));
  } elsif ($form eq 'unbox') {
    hit("unbox to type $binder_type");
  } else {
    hit('unknown value');
  }
}

# The tests that Lcnf_match.dispatch makes on an object for these
# constructors.
sub told_apart {
  my $blocks = grep { is_block($_) } @_;
  return if !@_;
  hit('object told apart: '
    . ($blocks == @_ ? 'block constructors only'
      : $blocks == 0 ? 'immediate constructors only'
      : 'immediate and block constructors'));
}

sub cases {
  my ($node, $types) = @_;
  my (undef, $var, @alts) = @$node;
  my $type_name;
  $type_name = string(shift @alts) if ref $alts[0] eq 'SCALAR';
  hit(defined $type_name ? 'match: naming the type'
    : 'match: not naming the type');
  my $is_scalar = $scalar{ $types->{$var} // '' };
  hit($is_scalar ? 'match: on a scalar' : 'match: on an object');
  my ($default, $unknown, @arms) = (0, 0);
  for my $alt (@alts) {
    if (is_form($alt, 'alt')) {
      my $ctor = $ctor{ string($alt->[1]) };
      if ($ctor) { push @arms, $ctor } else { $unknown = 1 }
    } elsif (is_form($alt, 'default')) {
      $default = 1;
    } else {
      hit('unknown alternative');
    }
  }
  hit('match: with a default') if $default;
  if ($unknown) {
    hit('match: on an unknown constructor (unsupported)');
    return;
  }
  if ($default) {
    my $all = defined $type_name ? $ctors_of{$type_name} : undef;
    if (!$all || !@$all) {
      hit('match: with a default on an unknown type (unsupported)');
      return;
    }
    @arms = @$all;
  }
  hit('match: with one arm') if @arms == 1;
  told_apart(@arms) if !$is_scalar;
}

sub code {
  my ($node, $types) = @_;
  while (1) {
    if (is_form($node, 'let')) {
      my (undef, $var, undef, $type, $value, $k) = @$node;
      $type = type($type);
      $types->{$var} = $type;
      hit("let of type $type");
      value($type, $var, $value, $k, $types);
      $node = $k;
    } elsif (is_form($node, 'uset') || is_form($node, 'sset')) {
      hit($initialising{$node} ? 'scalar field set after the allocation'
        : 'scalar field set elsewhere (unsupported)');
      $node = $node->[-1];
    } else {
      last;
    }
  }
  if (is_form($node, 'jp')) {
    my (undef, undef, $params, $body, $k) = @$node;
    hit('join point without parameters') if !@$params;
    for my $param (@$params) {
      my $type = type($param->[2]);
      $types->{ $param->[0] } = $type;
      hit("join point parameter of type $type");
    }
    code($body, $types);
    code($k, $types);
  } elsif (is_form($node, 'jmp')) {
    erased_arguments(@$node);
  } elsif (is_form($node, 'cases')) {
    cases($node, $types);
    for my $alt (@$node) {
      code($alt->[-1], $types)
        if is_form($alt, 'alt') || is_form($alt, 'default');
    }
  } elsif (is_form($node, 'ret')) {
  } elsif (is_form($node, 'unreach')) {
    hit('unreachable code');
  } else {
    hit('unknown code');
  }
}

sub read_module {
  my $file = "_lean/$module.lcnf";
  my $items = parse($file, slurp($file));
  (%decl, %ctor, %ctors_of, %missing, %initialising) = ();
  my @decls = grep { is_form($_, 'decl') } @$items;
  for my $item (@decls) {
    my (undef, $name, $root, $params, $result, $loc, $inline, $body)
      = @$item;
    $decl{ string($name) } = {
      params => [ map { string($_->[2]) } @$params ],
      result => string($result),
      body => $body->[0],
      c_name => $body->[0] eq 'extern' ? string($body->[1]) : '',
      root => $root eq 'root',
      code => $body->[1],
    };
  }
  for my $item (@$items) {
    if (is_form($item, 'inductive')) {
      my (undef, $type_name, @ctors) = @$item;
      my @numbered;
      for my $ctor (@ctors) {
        my (undef, $name, $cidx, $size, $usize, $ssize, $scalars) = @$ctor;
        my @scalars = @$scalars[1 .. $#$scalars];
        my $layout = { size => $size, usize => $usize, ssize => $ssize,
          scalars => scalar @scalars };
        $ctor{ string($name) } = $layout;
        push @numbered, $layout;
        hit('scalar field of type ' . type($_->[1])) for @scalars;
        hit('constructor: ' . (!is_block($layout) ? 'immediate'
          : $usize == 0 && $ssize == 0 ? 'block of values'
          : $size == 0 ? 'block with only scalar fields'
          : $usize > 0 ? 'block with USize fields'
          : 'block with other scalar fields'));
      }
      $ctors_of{ string($type_name) } = \@numbered;
    } elsif (is_form($item, 'missing')) {
      $missing{ string($item->[1]) } = 1;
      hit('missing declaration listed');
    } elsif (is_form($item, 'init-order') && @$item > 1) {
      hit('initialisation order given');
    }
  }
  for my $item (@decls) {
    my $decl = $decl{ string($item->[1]) };
    closed_term($decl) if $decl->{body} eq 'once' && !@{ $decl->{params} };
  }
  for my $item (@decls) {
    my (undef, $name, $root, $params, $result, $loc, $inline, $body)
      = @$item;
    my $decl = $decl{ string($name) };
    my $has_params = @$params > 0;
    my $form = $body->[0];
    my $kind =
      $form eq 'code' ? ($has_params ? 'function' : 'computed constant')
      : $form eq 'once' ? ($has_params
        ? 'closed term with parameters (unsupported)' : 'closed term')
      : $form eq 'init' ? ($has_params ? 'function set by an initialiser'
        : 'constant set by an initialiser')
      : $form eq 'import'
        ? ($has_params ? 'imported function' : 'imported constant')
      : $form eq 'extern' ? (!$has_params ? 'external constant'
        : $runtime{ $decl->{c_name} } ? 'function of the runtime'
        : 'C function')
      : $form eq 'extern-inline' ? 'inline external' : 'opaque external';
    hit("declaration: $kind");
    hit("inline attribute: $inline");
    hit('declaration: ' . (is_form($loc, 'loc') ? 'with a location'
      : 'without a location'));
    next unless $form eq 'code' || $form eq 'once' || $form eq 'init';
    if ($decl->{root}) {
      hit('declaration: root');
      hit('declaration: root with unboxed parameters or result')
        if !boxed_only($decl);
    }
    my %types;
    for my $param (@$params) {
      my $type = type($param->[2]);
      $types{ $param->[0] } = $type;
      hit("parameter of type $type");
    }
    hit('result of type ' . type($result));
    code($body->[1], \%types) if $form eq 'code' || $form eq 'once';
  }
}

for my $test (@tests) {
  $module = $test;
  die "$module: _lean/$module.lcnf not found\n" unless -f "_lean/$module.lcnf";
}
for my $test (@tests) {
  $module = $test;
  read_module();
}

printf "Test modules: %d\n\nAtoms:\n", scalar @tests;
for my $atom (sort keys %atom_count) {
  printf "%8d %4d  %s%s\n", $atom_count{$atom},
    scalar keys %{ $atom_modules{$atom} }, $atom,
    %reader_atom && !$reader_atom{$atom} ? '  (not named by the reader)'
    : '';
}
my @unread = grep { !$atom_count{$_} } sort keys %reader_atom;
print "Named by the reader, in no test module: @unread\n";
my @untyped = grep { !$type_count{$_} } sort keys %reader_type;
print "Types that the reader knows, in no test module: @untyped\n";

print "\nCases of the translation:\n";
my %expected = map { $_ => 1 } @cases;
my @reached = grep { $count{$_} } @cases;
push @reached, grep { !$expected{$_} } sort keys %count;
printf "%8d %4d  %s\n", $count{$_}, scalar keys %{ $modules{$_} }, $_
  for @reached;
my @unreached = grep { !$count{$_} } @cases;
printf "\nReached: %d of %d. In no test module:\n", scalar @reached,
  scalar @reached + scalar @unreached;
print "  $_\n" for @unreached;
END_OF_PERL
