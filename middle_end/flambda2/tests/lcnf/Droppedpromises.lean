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

/-! Promises are dropped while tasks wait for them, both while other tasks
keep the pool busy and at the end of the program. A task waiting for such a
promise receives `none` as in Lean, regardless of what else is running. -/

/-- The result task of a promise that is dropped immediately. -/
@[noinline] def lost : BaseIO (Task (Option Nat)) := do
  let p ← IO.Promise.new (α := Nat)
  return p.result?

/-- A task that runs until `stop` is set, and the task of a dropped
promise. -/
@[noinline] def busy (stop : IO.Ref Bool) :
    BaseIO (Task (Option Nat) × Task Unit) := do
  let ready ← IO.Promise.new (α := Unit)
  let work ← BaseIO.asTask do
    ready.resolve ()
    while !(← stop.get) do IO.sleep 1
  discard <| IO.wait ready.result?
  return (← lost, work)

@[noinline] def delayed (p : Task (Option Nat)) : Thunk Nat :=
  Thunk.mk fun _ => p.get.getD 0

@[noinline] def force (x : Thunk Nat) (note : IO.Promise Unit) :
    BaseIO Nat := do
  note.resolve ()
  return x.get

/-- Two tasks force a thunk that waits for a promise, which is then dropped.
The second task waits for the first, which holds the thunk. -/
@[noinline] def held : IO (Task Nat × Task Nat) := do
  let gate ← IO.Promise.new (α := Nat)
  let a ← IO.Promise.new (α := Unit)
  let b ← IO.Promise.new (α := Unit)
  let x := delayed gate.result?
  let low ← BaseIO.asTask (force x a) (prio := 0)
  discard <| IO.wait a.result?
  IO.sleep 50
  let high ← BaseIO.asTask (force x b) (prio := 8)
  discard <| IO.wait b.result?
  IO.sleep 50
  discard <| gate.isResolved
  return (low, high)

/-- Prints whether a promise was resolved while `main` held it, then the value
of its task once `main` has dropped it. `main` prints nothing at that point,
because the order of its output relative to that of the task would not be
fixed, even in Lean. -/
@[noinline] def report (t : Task (Option Nat)) (resolved : Task (Option Bool))
    (ready : IO.Promise Unit) : IO Unit := do
  ready.resolve ()
  IO.println s!"resolved: {← IO.wait resolved}"
  IO.println s!"at the end: {← IO.wait t}"

def main : IO Unit := do
  -- While another task runs.
  let stop ← IO.mkRef false
  let (dropped, work) ← busy stop
  IO.println s!"while busy: {← IO.wait dropped}"
  stop.set true
  discard <| IO.wait work
  -- While a task waits for a thunk held by the task that is waiting for the
  -- promise.
  let (low, high) ← held
  IO.println s!"held: {← IO.wait low} {← IO.wait high}"
  -- In a task with a dedicated domain, for a promise that the task created.
  let own ← IO.asTask (prio := .dedicated) do IO.wait (← lost)
  IO.println s!"dedicated: {← IO.ofExcept (← IO.wait own)}"
  -- At the end of the program: the promise is dropped when main returns.
  let ready ← IO.Promise.new (α := Unit)
  let resolved ← IO.Promise.new (α := Bool)
  let p ← IO.Promise.new (α := Nat)
  let _ ← IO.asTask (report p.result? resolved.result? ready)
  discard <| IO.wait ready.result?
  IO.sleep 50
  resolved.resolve (← p.isResolved)
