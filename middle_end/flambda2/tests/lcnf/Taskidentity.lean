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

/-! The address of an object is the same whichever thread asks for it. -/

unsafe def addrsImpl (xs : Array (Nat × String)) (_ : Nat) : Array USize :=
  xs.map ptrAddrUnsafe

@[implemented_by addrsImpl]
opaque addrs (xs : Array (Nat × String)) (salt : Nat) : Array USize

@[noinline] def fresh (n : Nat) : Array (Nat × String) :=
  (Array.range n).map fun i => (i, toString i)

/-- Allocates enough for the objects made before it to be moved. -/
@[noinline] def churn (n : Nat) : Nat := Id.run do
  let mut kept : List String := []
  let mut total := 0
  for i in [0:n] do
    kept := toString i :: kept
    if kept.length > 100 then kept := []
    total := total + i
  return total

def main : IO Unit := do
  -- Not known before the program runs, so that the arrays are made when
  -- `main` runs, once each.
  let extra := (← IO.monoMsNow) % 1
  -- Objects that are new when the tasks see them.
  let mut churned := 0
  for round in [0:20] do
    let xs := fresh (500 + extra + round % 2)
    let tasks := (List.range 4).map fun i =>
      Task.spawn fun _ =>
        let total := if i % 2 == 0 then 0 else churn 20000
        (addrs xs total, total)
    let here := addrs xs round
    let there := tasks.map Task.get
    let total := churn 50000
    let later := addrs xs total
    churned := churned + total + (there.map (·.2)).foldl (· + ·) 0
    if there.any (·.1 != here) || later != here then
      IO.println s!"round {round}: addresses differ"
  IO.println s!"new objects: done {churned}"
  -- Objects first seen by a task, and afterwards from here.
  let ys := fresh (2000 + extra)
  let first := (Task.spawn fun _ => addrs ys 0).get
  let total := churn 200000
  let second := (Task.spawn fun _ => addrs ys total).get
  IO.println s!"task first: {first == addrs ys total} {first == second} {total}"
  -- Objects made by a task.
  let made := Task.spawn fun _ =>
    let zs := fresh (1000 + extra)
    (zs, addrs zs 0)
  let (zs, there) := made.get
  let total := churn 100000
  IO.println s!"made by a task: {there == addrs zs total} {total}"
