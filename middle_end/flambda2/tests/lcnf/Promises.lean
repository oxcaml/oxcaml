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

/-! Promises, and tasks that wait for them. -/

def main : IO Unit := do
  let p : IO.Promise Nat ← IO.Promise.new
  IO.println s!"resolved: {← p.isResolved}"
  let doubled := p.result?.map fun v => v.map (· * 2)
  let chained := doubled.bind fun v => Task.spawn fun _ => v.getD 0 + 1
  let counter ← IO.mkRef 0
  let logged ← BaseIO.mapTask (t := chained) fun v => do
    counter.modify (· + v)
    return v + 100
  let q : IO.Promise String ← IO.Promise.new
  let both ← BaseIO.bindTask p.result? fun v =>
    return q.result?.map fun s => s!"{v} {s}"
  IO.println s!"state: {← IO.getTaskState doubled}"
  p.resolve 21
  IO.println s!"resolved: {← p.isResolved}"
  p.resolve 5
  IO.println s!"{p.result?.get} {doubled.get} {chained.get} {logged.get}"
  IO.println s!"{p.result!.get} {← IO.getTaskState doubled} {← counter.get}"
  IO.println s!"both finished: {← IO.hasFinished both}"
  q.resolve "done"
  IO.println s!"{both.get}"
  IO.println
    s!"{← IO.wait both} {← IO.waitAny [chained, doubled.map fun _ => 0]}"
  -- Tasks that run at the point where the promise is resolved, in the order
  -- in which Lean runs them. The task created last runs first.
  let r : IO.Promise Nat ← IO.Promise.new
  let order ← IO.mkRef ""
  let first ← BaseIO.mapTask (sync := true) (t := r.result?) fun _ =>
    order.modify (· ++ "1")
  let second ← BaseIO.mapTask (sync := true) (t := r.result?) fun _ =>
    order.modify (· ++ "2")
  let third ← BaseIO.mapTask (sync := true) (t := r.result?) fun _ =>
    order.modify (· ++ "3")
  r.resolve 0
  IO.println s!"order: {← order.get} {← IO.hasFinished first} {
    ← IO.hasFinished second} {← IO.hasFinished third}"
  -- A task that depends on a cancelled task is cancelled before anything
  -- can start it. This holds even when the task is waited for before the
  -- task resolving the promise has started it.
  let p : IO.Promise Unit ← IO.Promise.new
  let started : IO.Promise Unit ← IO.Promise.new
  let canceled ← BaseIO.mapTask (sync := true) (t := p.result?) fun _ =>
    IO.checkCanceled
  let holder ← BaseIO.mapTask (sync := true) (t := p.result?) fun _ => do
    started.resolve ()
    IO.sleep 300
  IO.cancel p.result?
  let resolver ← BaseIO.asTask (prio := .dedicated) (p.resolve ())
  let _ ← IO.wait started.result?
  IO.println s!"cancelled: {← IO.wait canceled}"
  let _ ← IO.wait holder
  let _ ← IO.wait resolver
