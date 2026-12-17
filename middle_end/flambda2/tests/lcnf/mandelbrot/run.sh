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
# writes PNG files, and renders two views of the Mandelbrot set. Then
# renders both again, small, and checks that the pixels are those that
# Lean computes, and that the files are PNG files of the size asked for.
#
# Usage: run.sh [WORK_DIR [WIDTH HEIGHT]]
#
# Environment, as for ../run.sh: OCAMLOPT (default: ocamlopt -I +unix
# -I +lean_runtime), LEAN (default: lean) and LEAN_TEST_LIBS (default:
# none).
#
# The program is made in WORK_DIR/mandelbrot, and the pictures are left
# there: mandel.png and mandel_zoom.png. What is compiled from Lean's
# libraries is kept in WORK_DIR/_lean, as ../run.sh does.

set -eu -o pipefail

work=${1:-$(mktemp -d)}
width=${2:-1200}
height=${3:-800}
here=$(cd "$(dirname "$0")" && pwd)
ocamlopt=${OCAMLOPT:-ocamlopt -I +unix -I +lean_runtime}
lean=${LEAN:-lean}
libs=${LEAN_TEST_LIBS:-}

mkdir -p "$work/mandelbrot/check"
cp "$here/Mandel.lean" "$here/main.ml" "$work/mandelbrot"
cd "$work/mandelbrot"
$ocamlopt -O3 -lean "$lean" -lean-dir ../_lean -I ../_lean -o mandel.exe \
  $libs Mandel.lean main.ml
./mandel.exe . "$width" "$height"

# The width and the height of a PNG file, from its signature and header.
png_size() {
  local bytes
  bytes=$(od -A n -t x1 -N 24 "$1" | tr -d ' \n')
  case $bytes in
    89504e470d0a1a0a0000000d49484452*) ;;
    *) echo "not a PNG file"; return 0 ;;
  esac
  echo "$((16#${bytes:32:8})) $((16#${bytes:40:8}))"
}

# Small enough for Lean's interpreter.
size="48 32"
samples=1
bands=4
cat > check/Check.lean <<END
import Mandel

def adler32 (bytes : ByteArray) : Nat := Id.run do
  let mut a := 1
  let mut b := 0
  for x in bytes.data do
    a := (a + x.toNat) % 65521
    b := (b + a) % 65521
  return b * 65536 + a

def main : IO Unit := do
  let (w, h) := ($(echo "$size" | tr ' ' ','))
  IO.println s!"whole set: Adler-32 of the pixels \\
    {adler32 (Mandel.render w h 2000 $samples $bands)}"
  IO.println s!"zoom: Adler-32 of the pixels \\
    {adler32 (Mandel.renderZoom w h 20000 $samples $bands)}"
END
LEAN_PATH=../_lean "$lean" --run check/Check.lean > check/expected
# shellcheck disable=SC2086
./mandel.exe check $size $samples $bands | grep Adler-32 > check/actual
failed=0
if ! diff check/expected check/actual; then
  echo "FAIL mandelbrot: the pixels are not those that Lean computes" >&2
  failed=1
fi
for file in check/mandel.png check/mandel_zoom.png; do
  if [ "$(png_size "$file")" != "$size" ]; then
    echo "FAIL mandelbrot: $file is not a PNG file of $size pixels" >&2
    failed=1
  fi
done
if [ "$failed" = 0 ]; then echo "PASS mandelbrot"; fi
exit "$failed"
