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

/-! A module imported by [Usesshapes]. The two modules are compiled
separately. -/

namespace Geo

inductive Shape where
  | circle (radius : Nat)
  | rect (width height : Nat)

def Shape.area : Shape → Nat
  | .circle r => 3 * r * r
  | .rect w h => w * h

structure Scale where
  factor : Float
  label : String

def Scale.apply (s : Scale) (x : Float) : Float := s.factor * x

def unitScale : Scale := { factor := 1.0, label := "unit" }

def total (shapes : List Shape) : Nat := shapes.foldl (· + ·.area) 0

initialize registry : IO.Ref (List String) ← IO.mkRef ["shapes"]

/-- Reads the state from this module, which other modules must share. -/
def registrySize : IO Nat := return (← registry.get).length

def summary : List String :=
  [toString (total [.circle 2, .rect 3 4]), unitScale.label]

/-! Declarations with names close to those that the compiler gives to
closed terms extracted from a declaration. They are not used in this module,
and [Fixed] is not declared. [Fixed._closed_b] is defined with a function
that Lean's compiler does not inline, so that a use of the constant is not
replaced by its value. -/

@[noinline]
def Fixed._closed_a (n : Nat) : Nat := n + 1000

def Fixed._closed_b : Nat := Fixed._closed_a 1000

end Geo
