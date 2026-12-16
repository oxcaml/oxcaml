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

# Compiles Mandel.lean with OxCaml, links it with an OxCaml client that
# writes PNG files, and renders two views of the Mandelbrot set.
#
# Usage: run.sh [WORK_DIR [WIDTH HEIGHT]]
#
# Environment, as for ../run.sh: OCAMLOPT (default: ocamlopt -I +unix
# -I +lean_runtime), LEAN (default: lean) and LEAN_TEST_LIBS (default:
# none).
#
# The pictures are left in WORK_DIR: mandel.png and mandel_zoom.png.

set -eu -o pipefail

work=${1:-$(mktemp -d)}
width=${2:-1200}
height=${3:-800}
here=$(cd "$(dirname "$0")" && pwd)
ocamlopt=${OCAMLOPT:-ocamlopt -I +unix -I +lean_runtime}
lean=${LEAN:-lean}
libs=${LEAN_TEST_LIBS:-}

mkdir -p "$work"
cp "$here/Mandel.lean" "$here/main.ml" "$work"
cd "$work"
$ocamlopt -O3 -lean "$lean" -o mandel.exe $libs Mandel.lean main.ml
./mandel.exe . "$width" "$height"
