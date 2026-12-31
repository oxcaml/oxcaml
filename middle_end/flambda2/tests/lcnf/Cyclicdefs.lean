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

/-! Constants that depend on themselves through a function (see Cyclic.lean).
Lean accepts such definitions only if they are unsafe. It computes each
constant when the module is initialised, and the function reads the constant
afterwards. -/

mutual

/-- Reads [seed], unless the argument is zero. -/
@[noinline] unsafe def fromSeed (n : Nat) : Nat :=
  if n == 0 then 41 else seed + n

unsafe def seed : Nat := fromSeed 0 + 1

end

/-- Computed from a constant that depends on itself, when the module is
initialised. -/
unsafe def doubledSeed : Nat := seed * 2

structure Stepper where
  step : Nat → Nat
  name : String

/-- A structure whose function refers to the structure. -/
unsafe def stepper : Stepper :=
  ⟨fun n => if n == 0 then stepper.name.length else stepper.step (n - 1) + 2,
   "stepper"⟩

mutual

@[noinline] unsafe def scaled (x : UInt64) : UInt64 :=
  if x == 0 then 6 else factor * x

/-- A scalar constant. -/
unsafe def factor : UInt64 := scaled 0 + 1

end

mutual

@[noinline] unsafe def halved (x : Float) : Float :=
  if x == 0 then 0.5 else half * x

unsafe def half : Float := halved 0

end
