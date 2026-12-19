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
# renders both views again at a small size, and checks that the pixels match
# those that Lean computes. The check covers both the pixels that the client
# receives and those that it writes to the files, which are decoded for the
# purpose.
#
# Usage: run.sh [WORK_DIR [WIDTH HEIGHT]]
# (If WORK_DIR is not given or is empty, a new temporary directory is used,
# which is removed at the end. WIDTH defaults to 1200 and HEIGHT to 800.)
#
# Environment, as for ../run.sh: OCAMLOPT (default: ocamlopt -I +unix
# -I +lean_runtime), LEAN (default: lean) and LEAN_TEST_LIBS (default:
# none).
#
# The program is built in WORK_DIR/mandelbrot, and the pictures mandel.png
# and mandel_zoom.png are left there. As in ../run.sh, the code compiled
# from Lean's libraries is kept in WORK_DIR/_lean.

set -eu -o pipefail

if [ -n "${1:-}" ]; then
  work=$1
else
  work=$(mktemp -d)
  trap 'rm -rf "$work"' EXIT
fi
width=${2:-1200}
height=${3:-800}
here=$(cd "$(dirname "$0")" && pwd)
# shellcheck source=SCRIPTDIR/../common.sh
. "$here/../common.sh"
read_settings || exit 2

mkdir -p "$work/mandelbrot/check"
cp "$here/Mandel.lean" "$here/main.ml" "$work/mandelbrot"
cd "$work/mandelbrot"
"${ocamlopt[@]}" -O3 -lean "$lean" -lean-dir ../_lean -I ../_lean \
  -o mandel.exe ${libs[@]+"${libs[@]}"} Mandel.lean main.ml
./mandel.exe . "$width" "$height"

# Prints "W H A" for a PNG file of W by H pixels of 8-bit RGB, where A is
# the Adler-32 checksum of its pixels as decoded from the file, or else a
# description of what is wrong with the file. Only filter 0 (none), which
# main.ml writes, is decoded.
png_pixels() {
  perl -e '
    use strict;
    use warnings;
    use Compress::Zlib ();
    my ($file) = @ARGV;
    open my $in, "<:raw", $file or die "$file: $!\n";
    my $data = do { local $/; <$in> };
    my $error = sub { print "$file: $_[0]\n"; exit 0 };
    $error->("no PNG signature") unless substr($data, 0, 8, "")
      eq "\x89PNG\r\n\x1a\n";
    my ($header, $idat, $end) = (undef, "", 0);
    while (length $data >= 12 && !$end) {
      my ($length, $kind) = unpack "Na4", $data;
      $error->("chunk $kind is cut short") if length $data < 12 + $length;
      my $body = substr $data, 8, $length;
      my $crc = unpack "N", substr($data, 8 + $length, 4);
      $error->("chunk $kind has a wrong CRC")
        if $crc != Compress::Zlib::crc32($kind . $body);
      substr($data, 0, 12 + $length) = "";
      if ($kind eq "IHDR") { $header = $body }
      elsif ($kind eq "IDAT") { $idat .= $body }
      elsif ($kind eq "IEND") { $end = 1 }
    }
    $error->("no IEND chunk") unless $end;
    $error->("something after IEND") if length $data;
    $error->("no IHDR chunk") unless defined $header && length $header == 13;
    my ($width, $height, $depth, $colour, @methods) = unpack "NNC5", $header;
    $error->("not 8-bit RGB without interlacing")
      unless $depth == 8 && $colour == 2 && "@methods" eq "0 0 0";
    my $raw = Compress::Zlib::uncompress($idat);
    $error->("the pixels do not decompress") unless defined $raw;
    my $stride = 3 * $width;
    $error->(sprintf "%d bytes of pixel rows; expected %d",
      length $raw, $height * ($stride + 1))
      unless length $raw == $height * ($stride + 1);
    my ($a, $b) = (1, 0);
    for my $y (0 .. $height - 1) {
      my $row = substr $raw, $y * ($stride + 1), $stride + 1;
      $error->("row $y has filter " . ord $row) if ord $row != 0;
      for my $byte (unpack "C*", substr $row, 1) {
        $a = ($a + $byte) % 65521;
        $b = ($b + $a) % 65521;
      }
    }
    print "$width $height ", $b * 65536 + $a, "\n";' "$1"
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
for view in "whole set:check/mandel.png" "zoom:check/mandel_zoom.png"; do
  file=${view#*:}
  wanted="$size $(sed -n "s/^${view%%:*}: Adler-32 of the pixels //p" \
    check/expected)"
  found=$(png_pixels "$file")
  if [ "$found" != "$wanted" ]; then
    echo "FAIL mandelbrot: $file holds $found (width, height, Adler-32" \
      "of the pixels); expected $wanted, from Lean" >&2
    failed=1
  fi
done
if [ "$failed" = 0 ]; then echo "PASS mandelbrot"; fi
exit "$failed"
