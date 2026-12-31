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

/-! The address of an object is the same whichever thread reads it. -/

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

/-- Runs [act] in a separate task and waits for it. -/
def inTask (act : IO α) : IO α := do
  IO.ofExcept (← IO.wait (← IO.asTask act))

def main : IO Unit := do
  -- Objects that are new when the tasks see them.
  let mut churned := 0
  for round in [0:20] do
    let xs ← fresh (500 + round % 2)
    let tasks ← (List.range 4).mapM fun i => IO.asTask do
      let total ← if i % 2 == 0 then pure 0 else churn 20000
      return (← addrs xs, total)
    let here ← addrs xs
    let mut there := []
    for task in tasks do
      there := (← IO.ofExcept (← IO.wait task)) :: there
    let total ← churn 50000
    let later ← addrs xs
    churned := churned + total + (there.map (·.2)).foldl (· + ·) 0
    if there.any (·.1 != here) || later != here then
      IO.println s!"round {round}: addresses differ"
  IO.println s!"new objects: done {churned}"
  -- Objects seen first by a task and then by the main thread.
  let ys ← fresh 2000
  let first ← inTask (addrs ys)
  let total ← churn 200000
  let second ← inTask (addrs ys)
  let here ← addrs ys
  IO.println s!"task first: {first == here} {first == second} {total}"
  -- Objects created by a task.
  let (zs, there) ← inTask do
    let zs ← fresh 1000
    return (zs, ← addrs zs)
  let total ← churn 100000
  IO.println s!"made by a task: {there == (← addrs zs)} {total}"
