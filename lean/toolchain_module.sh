#!/bin/sh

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

# Prints the implementation of the compiler's module Lean_toolchain (see
# driver/lean/lean_toolchain.mli): the name of the toolchain in lean/VERSION,
# and the version numbers and the commit of that toolchain, which are the
# constants of lean/runtime/lean_version.ml.
#
# The script fails, and so does the build of the compiler, unless the
# constants describe the toolchain that lean/VERSION names.
#
# Usage: toolchain_module.sh VERSION LEAN_VERSION_ML

set -eu

if [ $# -ne 2 ]; then
  echo "usage: $0 VERSION LEAN_VERSION_ML" >&2
  exit 2
fi
version=$1
constants=$2

# constant NAME
# Prints the value of the definition "let NAME = VALUE" of the runtime,
# without the quotes of a string. Prints nothing if there is no such
# definition on one line.
constant() {
  sed -n "s/^let $1 = \"\{0,1\}\([^\"]*\)\"\{0,1\}\$/\1/p" "$constants"
}

name=$(cat "$version")
major=$(constant major)
minor=$(constant minor)
patch=$(constant patch)
is_release=$(constant is_release)
special_desc=$(constant special_desc)
githash=$(constant githash)

# The tag of the toolchain that has this version, as Lean computes it
# (Lean.toolchain, in src/Init/Meta/Defs.lean of Lean's sources). The name of
# a toolchain is its origin, a colon and its tag.
case $is_release,$special_desc in
  true,) tag=v$major.$minor.$patch ;;
  true,*) tag=v$major.$minor.$patch-$special_desc ;;
  false,?*) tag=$special_desc ;;
  *) tag= ;;
esac

if [ -z "$tag" ] || [ "${name##*:}" != "$tag" ]; then
  if [ -z "$tag" ]; then
    of="no toolchain"
  else
    of="a toolchain with the tag \"$tag\""
  fi
  echo "lean/VERSION names the Lean toolchain \"$name\", but the constants" \
    "of lean/runtime/lean_version.ml (major = $major, minor = $minor," \
    "patch = $patch, is_release = $is_release, special_desc =" \
    "\"$special_desc\") are those of $of. Update the constants as" \
    "described in that file." >&2
  exit 1
fi

cat << EOF
let name = "$name"

let major = $major

let minor = $minor

let patch = $patch

let special_desc = "$special_desc"

let githash = "$githash"
EOF
