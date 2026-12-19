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

import Std.Sync.Mutex

/-! A task waits for the result of a dropped promise while it holds a mutex,
forces a thunk or modifies a reference. No thread of the pool is free to
resolve the promise: at first the pool has run no task, and at the end its
only task sleeps. -/

/-- The result of a promise that is dropped when this returns. -/
@[noinline] def droppedResult : BaseIO (Task (Option Nat)) := do
  let p ← IO.Promise.new (α := Nat)
  return p.result?

def main : IO Unit := do
  let mutex ← Std.Mutex.new 0
  let t ← droppedResult
  let v ← mutex.atomically do
    let x ← IO.wait t
    return x.getD 1
  IO.println s!"mutex: {v}"
  let t ← droppedResult
  let thunk := Thunk.mk fun _ => t.get.getD 2
  IO.println s!"thunk: {thunk.get}"
  let t ← droppedResult
  let r ← IO.mkRef 0
  r.modify fun x => x + t.get.getD 3
  IO.println s!"reference: {← r.get}"
  let busy ← IO.asTask (IO.sleep 2000)
  let t ← droppedResult
  let start ← IO.monoMsNow
  let v ← mutex.atomically do
    let x ← IO.wait t
    return x.getD 4
  let late := (← IO.monoMsNow) - start > 1000
  IO.println s!"busy: {v}{if late then ", late" else ""}"
  discard <| IO.wait busy
