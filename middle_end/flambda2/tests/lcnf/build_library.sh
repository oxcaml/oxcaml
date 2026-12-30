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

# build_library.sh LIBRARY MODULES [OPTION...]
#
# Makes the Lean library LIBRARY of MODULES, a list separated by commas, as
#   ocamlopt_lean OPTION... -lean-make-library LIBRARY -lean-modules MODULES
# does. That command compiles the units one after another. The script compiles
# them with make, each in a process of its own and as many at a time as there
# are processors (see "Making the library in steps" in
# lean/doc/LEAN-BUILD-RULES.md). It is run by the rules of the libraries, in
# a sandbox, where it also writes the directories export and obj. It also
# writes LIBRARY.key, which changes when a file of the library does.

set -eu
library=$1
modules=$2
shift 2
OPTIONS="$*"
export OPTIONS

ocamlopt_lean -lean-export-library export -lean-modules "$modules"
mkdir obj

# Each line of export/UNITS has a unit, a colon and the units on which it
# depends. The name of a unit can contain an apostrophe.
awk '
  {
    unit = substr($1, 1, length($1) - 1)
    printf "obj/%s.cmx: export/%s.lcnf", unit, unit
    for (i = 2; i <= NF; i++) printf " obj/%s.cmx", $i
    printf "\n\tocamlopt_lean $(OPTIONS) -c -lean-library-unit -I obj"
    printf " -o \"$@\" \"$<\"\n"
    units = units " obj/" unit ".cmx"
  }
  END { print "all:" units }' export/UNITS > units.mk

# The variables of a make that runs dune are cleared: its job server is not
# available here.
MAKEFLAGS='' MFLAGS='' make -s -f units.mk \
  -j "$(getconf _NPROCESSORS_ONLN)" all

# shellcheck disable=SC2086
ocamlopt_lean $OPTIONS -lean-make-library "$library" \
  -lean-from-export export -I obj
find "$library" -type f -exec cksum {} + | LC_ALL=C sort | cksum \
  > "$library.key"
