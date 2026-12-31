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

/-! A promise is dropped while a task of the pool waits and the main thread
does not. The callback on the dropped promise starts a task and needs the
result of that task before it returns. -/

/-- Drops a promise that has a synchronous callback. The callback starts a
task, obtains its result with `get` and passes it on through `out`. -/
@[noinline] def dropWithCallback (get : Task Nat → BaseIO Nat)
    (out : IO.Promise Nat) : BaseIO Unit := do
  let p ← IO.Promise.new (α := Nat)
  discard <| BaseIO.mapTask (sync := true) (t := p.result?) fun _ => do
    let started ← BaseIO.asTask (pure 20)
    out.resolve ((← get started) + 1)

/-- Waits for a task that depends on `t`. -/
def waitFor (t : Task Nat) : BaseIO Nat := do
  let mapped ← BaseIO.mapTask (fun v => pure (v + 100)) t
  IO.waitAny [mapped]

/-- Polls until `t` has finished. -/
partial def pollFor (t : Task Nat) : BaseIO Nat := do
  if ← IO.hasFinished t then
    return t.get + 200
  IO.sleep 1
  pollFor t

def run (name : String) (get : Task Nat → BaseIO Nat) : IO Unit := do
  let out ← IO.Promise.new (α := Nat)
  -- A task that waits for `out`, which leaves its thread with nothing to run.
  let waiting ← BaseIO.asTask (IO.wait out.result?)
  IO.sleep 100
  dropWithCallback get out
  -- The main thread polls, because a wait by the main thread could run the
  -- callback itself.
  while !(← IO.hasFinished waiting) do
    IO.sleep 1
  IO.println s!"{name}: {waiting.get}"

def main : IO Unit := do
  run "wait" waitFor
  run "poll" pollFor
