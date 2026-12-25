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

/-! Closed terms are computed where they are used, not when the module is
initialised. Lean extracts them into constants that are computed on first
use. -/

unsafe def tickImpl (n : Nat) : Nat :=
  unsafeBaseIO do
    let _ ← (IO.println s!"tick {n}").toBaseIO
    pure (n + 1)

/-- A function with a visible effect, so that evaluating a call to it at the
wrong time is visible in the output. -/
@[implemented_by tickImpl, noinline]
def tick (n : Nat) : Nat := n + 1

@[noinline] def guarded (b : Bool) : Nat :=
  if b then tick 41 else 0

@[noinline] def guardedOption (b : Bool) : Option Nat :=
  if b then some (tick 7) else none

/-! Closed terms that only convert and combine numbers are instead computed at
each use. The result must be the same as that of computing them once. -/

@[noinline] def scaled (x : Float) : Float :=
  x * ((4096 : UInt64).toFloat - 0.001) / (-(3 : UInt64).toFloat)

@[noinline] def shifted (i : Int) (j : Int8) (k : Int64) (l : ISize) :
    Int × Int8 × Int64 × ISize :=
  (i - (-5 : Int), j + (-7 : Int8), k * (-9 : Int64), l + (-11 : ISize))

def main : IO Unit := do
  IO.println "start"
  IO.println (scaled 2.5)
  IO.println (scaled (-0.0))
  IO.println (repr (shifted 3 100 (-4) 9))
  IO.println (repr (shifted (-(2 ^ 70)) (-128) 1 (-12)))
  IO.println (guarded false)
  IO.println (guardedOption false)
  IO.println (guarded true)
  IO.println (guardedOption true)
  -- Computed once, so there is no further tick. The argument is read from a
  -- reference, so that these calls are distinct from those above.
  let again ← IO.mkRef true
  IO.println (guarded (← again.get))
  IO.println (guardedOption (← again.get))
