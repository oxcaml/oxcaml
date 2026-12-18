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

/-! Text that is read is valid UTF-8. Invalid sequences are replaced in the
same way as by Lean's runtime. -/

def lines (bytes : ByteArray) : IO (List (List UInt8)) := do
  IO.FS.writeBinFile "textinput.tmp" bytes
  let h ← IO.FS.Handle.mk "textinput.tmp" .read
  let rec go (fuel : Nat) (acc : List (List UInt8)) :
      IO (List (List UInt8)) := do
    match fuel with
    | 0 => return acc.reverse
    | fuel + 1 =>
      let line ← h.getLine
      if line.isEmpty then return acc.reverse
      else go fuel (line.toUTF8.toList :: acc)
  go 100 []

def main : IO Unit := do
  IO.println s!"{← lines ⟨#[255, 97, 10]⟩}"
  IO.println s!"{← lines ⟨#[97, 10, 0xc3, 0xa9, 10, 0xc3, 10, 0xe2,
    0x82, 10, 0xe2, 0x82, 0xac, 10]⟩}"
  IO.println s!"{← lines ⟨#[0xf0, 0x9f, 0x98, 0x80, 0x80, 0xbf, 10, 0xc0,
    0x80, 0xed, 0xa0, 0x80, 0xf4, 0x90, 0x80, 0x80]⟩}"
  IO.println s!"{← lines ⟨#[0xff, 0xfe, 0x80, 0x80, 97, 0xf0, 0x9f, 10,
    0xe0, 0x80, 0x80, 0xf8, 0x88, 0x80, 0x80, 0x80]⟩}"
