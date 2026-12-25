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

/-! The addresses of many objects are obtained in time proportional to their
number, also while a worker of the task pool is idle. Further objects are
dropped soon after their addresses are read, so that the runtime removes the
records that it keeps of dead objects while the other objects are alive. The
addresses of those other objects must not change. If the time were
proportional to the square of the number of live objects, this test would
exceed its time limit. -/

unsafe def addrImpl {α : Type} (a : α) : USize := ptrAddrUnsafe a

/-- The address of an object. -/
@[implemented_by addrImpl]
def addr {α : Type} (_ : α) : USize := 0

@[noinline] def fresh (i : Nat) : String := toString i

def main : IO Unit := do
  let size ← IO.mkRef 400000
  let count ← size.get
  -- The worker that runs this task is idle once the task has finished.
  let task := Task.spawn fun _ => fresh 1
  IO.println s!"task: {task.get}"
  let live := (Array.range count).map fresh
  let before := live.map addr
  -- Objects that are dropped 5000 steps after their addresses are read. The
  -- arrays that are dropped at once make collections frequent.
  let mut recent : Array String := Array.replicate 5000 ""
  let mut odd := 0
  let mut dropped := 0
  for step in [0:20 * count] do
    let s := fresh step
    if addr s % 2 == 1 then odd := odd + 1
    recent := recent.set! (step % 5000) s
    dropped := dropped + (Array.replicate 48 s).size
  IO.println s!"objects with odd addresses: {odd}"
  IO.println s!"recent objects: {recent.size}, dropped arrays: {dropped / 48}"
  IO.println s!"addresses unchanged: {live.map addr == before}"
