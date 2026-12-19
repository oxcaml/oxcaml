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

# Compiles Demo.lean with OxCaml, links it with an OxCaml client, runs the
# result and compares its output with main.expected.
#
# Usage: run.sh [WORK_DIR]
# (If WORK_DIR is not given or is empty, a new temporary directory is used,
# which is removed at the end.)
#
# Environment, as for ../run.sh: OCAMLOPT (default: ocamlopt -I +unix
# -I +lean_runtime), LEAN (default: lean) and LEAN_TEST_LIBS (default:
# none).
#
# The program is built in WORK_DIR/demo. As in ../run.sh, the code compiled
# from Lean's libraries is kept in WORK_DIR/_lean, and the generated
# interface of the Lean module is left there.

set -eu -o pipefail

if [ -n "${1:-}" ]; then
  work=$1
else
  work=$(mktemp -d)
  trap 'rm -rf "$work"' EXIT
fi
here=$(cd "$(dirname "$0")" && pwd)
# shellcheck source=SCRIPTDIR/../common.sh
. "$here/../common.sh"
read_settings || exit 2

mkdir -p "$work/demo"
cp "$here/Demo.lean" "$here/main.ml" "$work/demo"
cd "$work/demo"
"${ocamlopt[@]}" -O3 -lean "$lean" -lean-dir ../_lean -I ../_lean \
  -o demo.exe ${libs[@]+"${libs[@]}"} Demo.lean main.ml
./demo.exe > demo.out
if ! diff "$here/main.expected" demo.out; then
  echo "FAIL demo: its output differs from main.expected" >&2
  exit 1
fi
echo "PASS demo"
