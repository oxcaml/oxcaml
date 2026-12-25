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

import Taskglobals

/-! References and thunks used by several tasks. -/

def expensive (n : Nat) : Nat := (List.range n).foldl (· + ·) 0

unsafe def awaitImpl (started : IO.Promise Unit) (gate : Task (Option Nat)) :
    Nat :=
  unsafeBaseIO do
    started.resolve ()
    return (← IO.wait gate).getD 0

/-- Resolves `started`, then waits for `gate` and returns its value. Tasks
compute this while holding a thunk or a reference. -/
@[implemented_by awaitImpl]
opaque await (started : IO.Promise Unit) (gate : Task (Option Nat)) : Nat

unsafe def countedImpl (forces : IO.Ref Nat) (n : Nat) : Nat :=
  unsafeBaseIO do
    forces.modify (· + 1)
    return expensive n

/-- `expensive n`, counting in `forces` how many times it is computed. -/
@[implemented_by countedImpl]
opaque counted (forces : IO.Ref Nat) (n : Nat) : Nat

unsafe def takeImpl (r : IO.Ref Nat) : BaseIO Nat := ST.Ref.take r

unsafe def putImpl (r : IO.Ref Nat) (a : Nat) : BaseIO Unit := ST.Ref.put r a

/-- `ST.Ref.take`, which empties `r` until `put` fills it. -/
@[implemented_by takeImpl]
opaque take (r : IO.Ref Nat) : BaseIO Nat

@[implemented_by putImpl]
opaque put (r : IO.Ref Nat) (a : Nat) : BaseIO Unit

def main : IO Unit := do
  -- `modify` is atomic: no update may be lost.
  let counter ← IO.mkRef 0
  let tasks ← (List.range 32).mapM fun i => IO.asTask do
    for _ in [0:2000] do
      counter.modify (· + 1)
      globalCounter.modify (· + 2)
    return i
  let ids ← tasks.mapM fun t => IO.ofExcept t.get
  IO.println s!"counter {← counter.get} {← globalCounter.get} \
    {ids.foldl (· + ·) 0}"
  -- The same with an array value: no push may be lost.
  let log ← IO.mkRef (#[] : Array Nat)
  let tasks ← (List.range 16).mapM fun i => IO.asTask do
    for j in [0:200] do
      log.modify (·.push (i * 1000 + j))
  for t in tasks do
    let _ ← IO.ofExcept t.get
  let entries ← log.get
  let expected := (List.range 16).flatMap fun i =>
    (List.range 200).map (i * 1000 + ·)
  IO.println s!"log {entries.size} \
    {entries.qsort (· < ·) == expected.toArray.qsort (· < ·)}"
  -- References and arrays of another module.
  let tasks ← (List.range 16).mapM fun i => IO.asTask do
    for j in [0:100] do
      globalLog.modify (·.push (i + j))
    return (globalTable.push i).foldl (· + ·) 0
  let mut sums := 0
  for t in tasks do
    sums := sums + (← IO.ofExcept t.get)
  let entries ← globalLog.get
  let expected := (List.range 16).flatMap fun i => (List.range 100).map (i + ·)
  IO.println s!"global {entries.size} \
    {entries.qsort (· < ·) == expected.toArray.qsort (· < ·)} {sums} \
    {globalTable.size}"
  -- `modifyGet`, `swap` and `set` from several tasks.
  let ticket ← IO.mkRef 0
  let tasks ← (List.range 16).mapM fun _ => IO.asTask do
    let mut mine := #[]
    for _ in [0:100] do
      mine := mine.push (← ticket.modifyGet fun n => (n, n + 1))
    return mine
  let mut all := #[]
  for t in tasks do
    all := all ++ (← IO.ofExcept t.get)
  let sorted := all.qsort (· < ·)
  IO.println s!"tickets {sorted.size} {sorted == Array.range 1600}"
  let slot ← IO.mkRef 0
  let tasks ← (List.range 16).mapM fun i => IO.asTask do
    let mut seen := #[]
    for j in [0:100] do
      seen := seen.push (← slot.swap (i * 100 + j + 1))
    return seen
  let mut swapped := #[]
  for t in tasks do
    swapped := swapped ++ (← IO.ofExcept t.get)
  -- Every value written is read back exactly once, the last one by the main
  -- thread.
  let read := (swapped.push (← slot.get)).qsort (· < ·)
  IO.println s!"swap {read == Array.range 1601}"
  -- A reference created by a task and returned.
  let made ← IO.asTask do
    let r ← IO.mkRef #[1, 2, 3]
    r.modify (·.push 4)
    return r
  let r ← IO.ofExcept made.get
  r.modify (·.push 5)
  IO.println s!"returned {← r.get}"
  -- A thunk forced by many tasks is computed once, and all see its value.
  let forces ← IO.mkRef 0
  let thunk := Thunk.mk fun _ => counted forces 100000
  let tasks := (List.range 32).map fun i => Task.spawn fun _ => thunk.get + i
  IO.println s!"thunk {(tasks.map Task.get).foldl (· + ·) 0} {thunk.get}"
  -- Read after the line above, and hence every task, has been computed.
  IO.println s!"computed {← forces.get} times"
  let arrayThunk := Thunk.mk fun _ => Array.range 50
  let tasks := (List.range 32).map fun i => Task.spawn fun _ =>
    (arrayThunk.get.push i).foldl (· + ·) 0
  IO.println s!"thunk {(tasks.map Task.get).foldl (· + ·) 0} \
    {arrayThunk.get.size}"
  -- A low-priority task that holds a thunk or a reference while waiting for
  -- a promise continues once the promise is resolved. At the same time, more
  -- higher-priority tasks than there are workers are waiting for the thunk
  -- or the reference.
  let gate : IO.Promise Nat ← IO.Promise.new
  let started : IO.Promise Unit ← IO.Promise.new
  let held := Thunk.mk fun _ => await started gate.result?
  let owner := Task.spawn (prio := .default) fun _ => held.get
  let _ ← IO.wait started.result?
  let waiters := (List.range 100).map fun i =>
    Task.spawn (prio := .max) fun _ => held.get + i
  gate.resolve 42
  IO.println s!"held thunk {owner.get} \
    {(waiters.map Task.get).foldl (· + ·) 0}"
  let gate : IO.Promise Nat ← IO.Promise.new
  let started : IO.Promise Unit ← IO.Promise.new
  let cell ← IO.mkRef 1
  let owner ← IO.asTask (prio := .default) do
    cell.modify fun v => v + await started gate.result?
  let _ ← IO.wait started.result?
  let waiters ← (List.range 100).mapM fun _ =>
    IO.asTask (prio := .max) cell.get
  gate.resolve 42
  let _ ← IO.ofExcept owner.get
  let mut seen := 0
  for t in waiters do
    seen := seen + (← IO.ofExcept t.get)
  IO.println s!"held reference {← cell.get} {seen}"
  -- A reference is taken before any other task can reach it, then passed to
  -- a task that reads it. The task waits for the value to be put back.
  let cell ← IO.mkRef 1
  let old ← take cell
  let started : IO.Promise Unit ← IO.Promise.new
  let reader ← IO.asTask (prio := .dedicated) do
    started.resolve ()
    cell.get
  let _ ← IO.wait started.result?
  IO.sleep 50
  put cell (old + 1)
  IO.println s!"taken reference {← IO.ofExcept reader.get}"
