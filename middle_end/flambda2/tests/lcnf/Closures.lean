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

/-! Closures, partial application and over-application. -/

def compose (f : β → γ) (g : α → β) : α → γ := fun x => f (g x)

def applyN (n : Nat) (f : α → α) (x : α) : α :=
  match n with
  | 0 => x
  | n + 1 => applyN n f (f x)

def add3 (a b c : Nat) : Nat := a + b + c

def curried : Nat → Nat → Nat := fun a => let k := a * 2; fun b => k + b

def mkCounter (step : Nat) : Nat → List Nat → List Nat :=
  fun start xs => xs.map (fun x => start + step * x)

def pipeline : List (Nat → Nat) := [(· + 1), (· * 2), add3 1 2, curried 5]

def scaleBy (k : Float) : Float → Float := fun x => k * x

def results : List String :=
  [ toString (compose (· + 1) (· * 2) 5),
    toString (applyN 10 (· + 3) 0),
    toString (applyN 3 (compose (· * 2) (· + 1)) 1),
    toString ((add3 1) 2 3), toString ((add3 1 2) 3),
    toString (curried 3 4),
    toString (mkCounter 10 1 [1, 2, 3]),
    toString (pipeline.map (· 10)),
    toString (pipeline.foldl (fun acc f => f acc) 0),
    toString ([1.0, 2.0].map (scaleBy 1.5)),
    toString ((List.range 5).zipWith (· * ·) [5, 4, 3, 2, 1]) ]
