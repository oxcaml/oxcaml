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

/-! The constant subterms of [main] are computed where they stand, as
described under "Closed terms" in lean/doc/LEAN-SEMANTIC-DIFFERENCES.md. Lean
computes each of them when it is first used, and never computes [unused]. The
function [later] contains a constant subterm that [main] also contains. Lean
computes it once for both, and here it is computed once for each.
Mainclosed.stdout.expected contains the output of the program that OxCaml
builds. -/

unsafe def tickImpl (n : Nat) : Nat :=
  unsafeBaseIO do
    let _ ← (IO.println s!"tick {n}").toBaseIO
    pure (n + 1)

/-- A function with a visible effect, so that the number of times that a call
to it is evaluated, and when, is visible in the output. -/
@[implemented_by tickImpl, noinline]
def tick (n : Nat) : Nat := n + 1

/-- Contains [later], which is declared after [main]. -/
initialize afterMain : IO.Ref (Nat → Nat) ← IO.mkRef id

def main (args : List String) : IO Unit := do
  IO.println "start"
  let unused := tick 10
  let sum := tick 20 + tick 30
  IO.println "middle"
  if !args.isEmpty then IO.println s!"unused {unused}"
  IO.println s!"sum {sum}"
  IO.println s!"sum {sum}"
  let shared := tick 40
  IO.println s!"shared {shared}"
  IO.println s!"later {(← afterMain.get) 1} {(← afterMain.get) 2}"

/-- Lean compiles [main] first. This function therefore refers to the closed
term that Lean moved out of [main] for [tick 40]. -/
@[noinline] def later (n : Nat) : Nat := tick 40 + n

initialize afterMain.set later
