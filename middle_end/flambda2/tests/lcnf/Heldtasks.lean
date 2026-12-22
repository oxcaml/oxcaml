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

/-! A task that runs on the stack of the code that waits for it takes a
reference and returns, and the waiting code puts the value back later. In
between, that code holds the reference, so its wait for a dropped promise
does not run a callback that modifies the same reference. In `two`, the task
takes a second reference, which the waiting code puts back before or after
it takes the first. -/

@[noinline] def schedule (r : IO.Ref Nat) : BaseIO (Task Unit) := do
  let p ← IO.Promise.new (α := Unit)
  BaseIO.mapTask (sync := true) (fun _ => r.modify (· + 1)) p.result?

@[noinline] def dropped : BaseIO (Task (Option Unit)) := do
  let gate ← IO.Promise.new (α := Unit)
  return gate.result?

unsafe def one (inTask : Bool) : IO Nat := do
  let r ← IO.mkRef 0
  let job ← schedule r
  let gate ← dropped
  let x ← if !inTask then r.take else do
    let t ← BaseIO.mapTask (sync := true) (fun _ => r.take) (Task.pure ())
    IO.wait t
  discard <| IO.wait gate
  r.put (x + 100)
  IO.wait job
  r.get

unsafe def two (overlapping : Bool) : IO Nat := do
  let r ← IO.mkRef 0
  let q ← IO.mkRef 5
  let t ← BaseIO.mapTask (sync := true) (fun _ => q.take) (Task.pure ())
  let y ← IO.wait t
  let job ← schedule r
  let gate ← dropped
  if !overlapping then q.put y
  let x ← r.take
  if overlapping then q.put y
  discard <| IO.wait gate
  r.put (x + 100)
  IO.wait job
  r.get

unsafe def main : IO Unit := do
  IO.println s!"{← one false} {← one true} {← two false} {← two true}"
