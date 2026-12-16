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

/-! Byte arrays and float arrays. -/

def ba : ByteArray := ⟨#[1, 2, 3, 250, 0, 77, 128, 255, 9, 10]⟩

def showB (b : ByteArray) : String := toString b.toList

def bytes : List String :=
  [showB ba, toString ba.size, toString ba.usize, toString (ba.get! 3),
   toString (ba.get! 30), toString ba[2]!, toString (ba.set! 1 99 |> showB),
   showB (ba.set! 100 1), showB (ba.push 42), showB (ByteArray.empty.push 1),
   showB (ba.extract 2 5), showB (ba.copySlice 1 (ByteArray.mk #[0, 0, 0]) 1 5),
   showB (ba ++ ba), toString (ba.toUInt64LE!), toString (ba.toUInt64BE!),
   toString ba.hash, toString (ByteArray.empty.hash),
   toString ((ba.extract 0 7).hash), toString (ba == ba.set! 0 1),
   toString (ba == ba.set! 0 9), toString (ba.data.map (·.toNat)),
   toString (ByteArray.mk (Array.replicate 5 7) |>.toList),
   toString (String.fromUTF8? ⟨#[104, 105]⟩),
   toString (String.fromUTF8? ⟨#[255, 105]⟩),
   toString (String.fromUTF8? ⟨#[0xed, 0xa0, 0x80]⟩),
   toString ("héllo".toUTF8.toList),
   toString (ba.foldl (fun n b => n + b.toNat) 0),
   showB (ByteArray.emptyWithCapacity 10 |>.push 5 |>.push 6)]

def fa : FloatArray := ⟨#[1.5, -2.25, 3, 0.1]⟩

def showFA (a : FloatArray) : String := toString a.toList

def floats : List String :=
  [showFA fa, toString fa.size, toString fa.usize, toString (fa.get! 1),
   toString (fa.get! 10), toString fa[3]!, showFA (fa.set! 0 9),
   showFA (fa.set! 9 9), showFA (fa.push 7.5), showFA (FloatArray.empty.push 1),
   toString (fa.data.map (· * 2)), toString (fa.foldl (· + ·) 0),
   showFA (FloatArray.emptyWithCapacity 3 |>.push 2 |>.push 4)]

def results : List String := bytes ++ floats
