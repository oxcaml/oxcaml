/-
                                   OxCaml
                                Jane Street

                                MIT License

  Copyright (c) 2026 Jane Street Group LLC
  opensource-contacts@janestreet.com

  Permission is hereby granted, free of charge, to any person obtaining a
  copy of this software and associated documentation files (the "Software"),
  to deal in the Software without restriction, including without limitation
  the rights to use, copy, modify, merge, publish, distribute, sublicense,
  and/or sell copies of the Software, and to permit persons to whom the
  Software is furnished to do so, subject to the following conditions:

  The above copyright notice and this permission notice shall be included
  in all copies or substantial portions of the Software.

  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
  THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
  FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
  DEALINGS IN THE SOFTWARE.
-/

import Mandel

/-! The pixels of the two views of `Mandel`, as Lean computes them. Prints the
Adler-32 checksum of the pixels of each view in the form in which the client
prints it, then, for each of the files that the client writes, the line that
`lean_test png` prints for it. The arguments are the width, the height, the
samples and the bands, as for the client.
-/

def adler32 (bytes : ByteArray) : Nat := Id.run do
  let mut a := 1
  let mut b := 0
  for x in bytes.data do
    a := (a + x.toNat) % 65521
    b := (b + a) % 65521
  return b * 65536 + a

def main (args : List String) : IO UInt32 := do
  match args.map String.toNat? with
  | [some width, some height, some samples, some bands] =>
    let views :=
      [("whole set", "mandel.png",
          adler32 (Mandel.render width height 2000 samples bands)),
        ("zoom", "mandel_zoom.png",
          adler32 (Mandel.renderZoom width height 20000 samples bands))]
    for (name, _, checksum) in views do
      IO.println s!"{name}: Adler-32 of the pixels {checksum}"
    for (_, file, checksum) in views do
      IO.println s!"{file}: {width}x{height}, Adler-32 of the pixels {checksum}"
    return 0
  | _ =>
    IO.eprintln "usage: Check WIDTH HEIGHT SAMPLES BANDS"
    return 2
