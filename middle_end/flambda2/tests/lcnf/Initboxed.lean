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

/-! A constant scalar that an initialiser boxes is computed when it is first
used. Lean computes it when the module is initialised, as described under
"Closed terms" in lean/doc/LEAN-SEMANTIC-DIFFERENCES.md. The condition below is
false, so the constant is never used. The program that Lean builds therefore
prints `tick 7` before `main` starts, and the program that OxCaml builds does
not. Initboxed.stdout.expected contains the output of the latter. -/

unsafe def tickImpl (n : Nat) : Nat :=
  unsafeBaseIO do
    let _ ← (IO.println s!"tick {n}").toBaseIO
    pure (n + 1)

@[implemented_by tickImpl, noinline]
def tick (n : Nat) : Nat := n + 1

initialize guardedBox : Option UInt64 ← do
  if (← IO.getEnv "LEAN_TEST_VARIABLE_THAT_IS_NOT_SET").isSome then
    pure (some (UInt64.ofNat (tick 7)))
  else pure none

def main : IO Unit := do
  IO.println s!"{guardedBox}"
