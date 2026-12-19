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

# Compiles the Unix library and the Lean runtime into DIR with the boot
# compiler, which has no Unix library (dune builds that library only in the
# main context). The outputs are unix.cmxa, libunix_stubs.a,
# lean_runtime.cmxa, liblean_runtime_stubs.a and their interfaces. Programs
# are then linked with
#   ocamlopt -I DIR unix.cmxa lean_runtime.cmxa ...
#
# Usage: build_runtime.sh OXCAML_ROOT DIR [RUNTIME_SOURCE_DIR]
# (Run after "make boot-compiler" in OXCAML_ROOT. RUNTIME_SOURCE_DIR defaults
# to OXCAML_ROOT/lean/runtime.)
#
# Environment: CC, the C compiler for the stubs, with any options (default:
# cc).

set -eu -o pipefail

if [ $# -lt 2 ] || [ $# -gt 3 ]; then
  echo "usage: $0 OXCAML_ROOT DIR [RUNTIME_SOURCE_DIR]" >&2
  exit 2
fi
# Absolute, since they are used after changing to DIR.
root=$(cd "$1" && pwd)
dir=$2
runtime=$(cd "${3:-$root/lean/runtime}" && pwd)
unix=$root/otherlibs/unix

ocamlopt=("$root/_build/_bootinstall/bin/ocamlopt" -nostdlib
  -I "$root/_build/default/stdlib/build" -I "$root/_build/default/runtime")
read -r -a cc <<< "${CC:-cc}"

# dune_field FILE FIELD
# Prints the elements of the first field (FIELD ELEMENT...) of the dune file
# FILE, one per line, however the field is laid out. Fails if there is no
# such field, if it is empty, or if an element is not a plain name.
dune_field() {
  perl -e '
    use strict;
    use warnings;
    my ($file, $field) = @ARGV;
    open my $in, "<", $file or die "$file: $!\n";
    my $text = do { local $/; <$in> };
    # Comments, which run to the end of the line.
    $text =~ s/;.*//g;
    $text =~ /\(\Q$field\E(\s[^()]*)?\)/
      or die "$file: cannot read the field ($field ...)\n";
    my @elements = split " ", $1 // "";
    @elements or die "$file: the field ($field) is empty\n";
    for (@elements) {
      /^\w+$/ or die "$file: ($field ...) contains $_, which is not a name\n";
    }
    print "$_\n" for @elements;' "$1" "$2"
}

mkdir -p "$dir"
cd "$dir"

# The C stubs are those listed in otherlibs/unix/dune.
stubs=$(dune_field "$unix/dune" names)
objects=()
for stub in $stubs; do
  "${cc[@]}" -c -O2 -fno-strict-aliasing -fwrapv -D_FILE_OFFSET_BITS=64 \
    -I "$root/runtime" -I "$unix" -o "$stub.o" "$unix/$stub.c"
  objects+=("$stub.o")
done
ar rc libunix_stubs.a "${objects[@]}"
ranlib libunix_stubs.a

cp "$unix/unix.mli" "$unix/unix.ml" .
"${ocamlopt[@]}" -c -g unix.mli
"${ocamlopt[@]}" -c -g unix.ml
"${ocamlopt[@]}" -a -o unix.cmxa unix.cmx -cclib -lunix_stubs

cp "$runtime"/*.ml "$runtime"/*.mli "$runtime"/*.c .
# The C stubs and the modules, in the order of compilation, are those listed
# in lean/runtime/dune.
stubs=$(dune_field "$runtime/dune" names)
modules=$(dune_field "$runtime/dune" modules)
objects=()
for stub in $stubs; do
  "${cc[@]}" -c -O2 -fno-strict-aliasing -fwrapv -I "$root/runtime" \
    -I "$unix" -o "$stub.o" "$stub.c"
  objects+=("$stub.o")
done
ar rc liblean_runtime_stubs.a "${objects[@]}"
ranlib liblean_runtime_stubs.a
# The file that lean/runtime/dune generates.
"${ocamlopt[@]}" -config | awk '
  $1 == "architecture:" { printf "let architecture = \"%s\"\n", $2 }
  $1 == "system:" { printf "let system = \"%s\"\n", $2 }' > lean_target.ml
objects=()
for m in $modules; do
  if [ -f "$m.mli" ]; then "${ocamlopt[@]}" -c -O3 "$m.mli"; fi
  # A module without an implementation only declares signatures.
  if [ -f "$m.ml" ]; then
    "${ocamlopt[@]}" -c -O3 "$m.ml"
    objects+=("$m.cmx")
  fi
done
"${ocamlopt[@]}" -a -o lean_runtime.cmxa "${objects[@]}" \
  -cclib -llean_runtime_stubs
