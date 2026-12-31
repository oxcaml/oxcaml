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

import Std.Data.ByteSlice

/-! Equality of byte slices: `ByteSlice.beq`, which compares the bytes of two
slices wherever they are in their arrays. -/

/-- The bytes `first`, `first + 1` and so on, modulo 256. -/
@[noinline] def bytes (size first : Nat) : ByteArray := Id.run do
  let mut result := ByteArray.empty
  for i in [0:size] do
    result := result.push (first + i).toUInt8
  return result

def results : List String :=
  let short := bytes 4 1
  let longer := bytes 5 0
  -- `big` and `shifted.toByteSlice 3` have the same thousand bytes, in several
  -- leaves of their arrays.
  let big := bytes 1000 0
  let shifted := bytes 1003 253
  let changed := big.set! 700 9
  let whole := short.toByteSlice
  [toString (whole == whole),
    toString (whole == longer.toByteSlice 1 5),
    toString (whole == longer.toByteSlice 1 4),
    toString (whole == longer.toByteSlice 0 4),
    toString (whole.slice 1 3 == longer.toByteSlice 2 4),
    toString (short.toByteSlice 2 2 == longer.toByteSlice 5 5),
    toString ((∅ : ByteSlice) == short.toByteSlice 4),
    toString ((∅ : ByteSlice) == whole),
    toString (big.toByteSlice == shifted.toByteSlice 3),
    toString (big.toByteSlice 255 258 == shifted.toByteSlice 258 261),
    toString (big.toByteSlice 255 258 == shifted.toByteSlice 257 260),
    toString (big.toByteSlice == changed.toByteSlice),
    toString (big.toByteSlice 0 700 == changed.toByteSlice 0 700),
    toString (big.toByteSlice 700 701 == changed.toByteSlice 700 701),
    toString (big.toByteSlice 701 == changed.toByteSlice 701),
    toString (big.toByteSlice 0 256 == big.toByteSlice 256 512)]
