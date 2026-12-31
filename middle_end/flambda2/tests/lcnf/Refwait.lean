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

/-! A reference is modified by a function that waits for a task, while a
promise whose callback modifies the same reference has been dropped. The
wait, which holds the reference, does not run the callback, because the
callback would then wait for the reference indefinitely. The time at which
the callback runs depends on when the promise is found to be dropped, and is
not visible in the output. -/

@[noinline] def schedule (r : IO.Ref Nat) : BaseIO Unit := do
  let p ← IO.Promise.new (α := Unit)
  BaseIO.chainTask p.result? (sync := true) fun _ => r.modify (· + 1)

@[noinline] def useResult (t : Task Nat) (n : Nat) : Nat := n + t.get

@[noinline] def sleeper : BaseIO (Task Nat) := do
  let started ← IO.mkRef false
  let t ← BaseIO.asTask (prio := .dedicated) do
    started.set true
    IO.sleep 150
    pure 1
  while !(← started.get) do IO.sleep 1
  return t

/-- Modifies a reference while a task runs. The task is waited for inside the
modification, or before it when `wait` is true. -/
@[noinline] def run (wait : Bool) : IO Unit := do
  let r ← IO.mkRef 0
  schedule r
  let t ← sleeper
  if wait then
    let x ← IO.wait t
    r.modify (· + x)
  else
    r.modify (useResult t)
  IO.println s!"modified (wait {wait}): {decide ((← r.get) ≥ 1)}"

def main : IO Unit := do
  run false
  run true
