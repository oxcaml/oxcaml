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
import Std.Data.HashSet

/-! The address of an object identifies it for as long as it lives. -/

/-! Every step is an action, so that Lean's compiler cannot merge two of them.
Each allocation and each read of the addresses happens exactly once, at the
point where it is written. -/

unsafe def addrsImpl (xs : Array (Nat × String)) : BaseIO (Array USize) :=
  pure (xs.map ptrAddrUnsafe)

@[implemented_by addrsImpl]
opaque addrs (xs : Array (Nat × String)) : BaseIO (Array USize)

@[noinline] def fresh (n : Nat) : BaseIO (Array (Nat × String)) :=
  pure ((Array.range n).map fun i => (i, toString i))

/-- Allocates enough to cause objects allocated earlier to be moved. -/
@[noinline] def churn (n : Nat) : BaseIO Nat := pure <| Id.run do
  let mut kept : List String := []
  let mut total := 0
  for i in [0:n] do
    kept := toString i :: kept
    if kept.length > 100 then kept := []
    total := total + i
  return total

def distinct (xs : Array USize) : Nat := Id.run do
  let mut seen : Std.HashSet USize := {}
  for x in xs do
    seen := seen.insert x
  return seen.size

def main : IO Unit := do
  let size ← IO.mkRef 3000
  let xs ← fresh (← size.get)
  let ys ← fresh (← size.get)
  let first ← addrs xs
  let others ← addrs ys
  -- Two arrays of 3000 objects each, all of them distinct.
  IO.println s!"distinct before: {distinct (first ++ others)}"
  let total ← churn 400000
  let second ← addrs xs
  let others' ← addrs ys
  let total' ← churn 400000
  let third ← addrs xs
  IO.println s!"churned {total} {total'}"
  IO.println s!"same after allocation: {first == second}"
  IO.println s!"same again: {second == third}"
  IO.println s!"others the same: {others == others'}"
  IO.println s!"distinct after: {distinct (third ++ others')}"
  IO.println s!"sizes: {xs.size} {ys.size}"
