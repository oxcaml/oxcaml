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

/-! Unboxed scalars: fixed-width integers, floats, and structures holding
them. -/

/-- Returns its argument. Lean's compiler does not inline this function, so
it cannot compute at compile time a result that depends on a call of it. -/
@[noinline] def input {α : Type} (a : α) : α := a

structure Pixel where
  r : UInt8
  g : UInt8
  b : UInt8
  weight : Float
  id : UInt64
  index : USize
  label : String

def Pixel.brightness (p : Pixel) : Float :=
  (p.r.toFloat + p.g.toFloat + p.b.toFloat) * p.weight

def mkPixel (n : Nat) : Pixel :=
  { r := n.toUInt8, g := (n * 2).toUInt8, b := (n * 3).toUInt8,
    weight := 0.5, id := n.toUInt64 * 1000000007, index := n.toUSize,
    label := "p" ++ toString n }

def sumU32 (n : Nat) : UInt32 := Id.run do
  let mut acc : UInt32 := 0
  for i in [0:n] do
    acc := acc * 31 + i.toUInt32
  return acc

def wrap8 (a b : UInt8) : UInt8 := a * b + 200

def mix64 (x : UInt64) : UInt64 :=
  let x := x ^^^ (x >>> 33)
  let x := x * 0xff51afd7ed558ccd
  x ^^^ (x >>> 29)

def hyp (a b : Float) : Float := Float.sqrt (a * a + b * b)

def results : List String :=
  let p := mkPixel 100
  [ toString p.r, toString p.g, toString p.b, toString p.id, toString p.index,
    p.label, toString p.brightness,
    toString (sumU32 1000),
    toString (wrap8 17 19),
    toString (mix64 12345),
    toString (hyp 3 4),
    toString ((2 : Float) / 3),
    toString (input (10 : UInt16) - 11),
    toString (input (7 : USize) * 6),
    toString (decide ((1.5 : Float) < 2.5)),
    toString (input (255 : UInt8) == 255) ]
