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

# Compiles Demo.lean with OxCaml, links it with an OxCaml client and runs
# the result.
#
# Usage: run.sh [WORK_DIR]
#
# Environment, as for ../tests/run.sh: OCAMLOPT (default: ocamlopt -I +unix
# -I +lean_runtime), LEAN (default: lean) and LEAN_TEST_LIBS (default:
# unix.cmxa lean_runtime.cmxa).
#
# The generated interface of the Lean module is left in WORK_DIR/_lean.

set -eu -o pipefail

work=${1:-$(mktemp -d)}
here=$(cd "$(dirname "$0")" && pwd)
ocamlopt=${OCAMLOPT:-ocamlopt -I +unix -I +lean_runtime}
lean=${LEAN:-lean}
libs=${LEAN_TEST_LIBS:-unix.cmxa lean_runtime.cmxa}

mkdir -p "$work"
cp "$here/Demo.lean" "$here/main.ml" "$work"
cd "$work"
$ocamlopt -O3 -I _lean -lean "$lean" -o demo.exe $libs _lean/lean_lib.cmxa \
  Demo.lean main.ml
./demo.exe
