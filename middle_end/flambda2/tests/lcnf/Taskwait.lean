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

/-! Waiting for tasks: promises, `IO.wait`, `IO.waitAny`, cancellation and
the states of tasks. -/

def spin (limit : Nat) : BaseIO Nat := do
  let mut n := 0
  while !(← IO.checkCanceled) && n < limit do
    n := n + 1
    IO.sleep 1
  return n

/-- Waits for `winner` or `loser` with a standard output that holds the only
reference to a new promise. The result task of that promise is passed back
through `started`. -/
@[noinline] def waitWith (started : IO.Promise (Task (Option Nat)))
    (winner loser : Task (Option Unit)) : BaseIO Unit := do
  let p : IO.Promise Nat ← IO.Promise.new
  let stream := { ← IO.getStdout with putStr := fun _ => p.resolve 1 }
  IO.withStdout stream do
    started.resolve p.result?
    discard <| IO.waitAny [winner, loser]

/-- The result task of the promise created by `waitWith`, returned once the
wait in `waitWith` has ended. -/
@[noinline] def waitEnded (loser : Task (Option Unit)) :
    BaseIO (Task (Option Nat)) := do
  let started : IO.Promise (Task (Option Nat)) ← IO.Promise.new
  let winner : IO.Promise Unit ← IO.Promise.new
  let work ← BaseIO.asTask (waitWith started winner.result? loser)
  let some result ← IO.wait started.result? | return Task.pure (some 99)
  IO.sleep 100
  winner.resolve ()
  discard <| IO.wait work
  return result

def main : IO Unit := do
  -- A promise resolved by another task.
  let p : IO.Promise Nat ← IO.Promise.new
  let waiting := p.result?.map fun v => v.getD 0 + 1
  let mapped ← BaseIO.mapTask (t := waiting) fun v => pure (v * 2)
  IO.println s!"states {← IO.getTaskState p.result?} \
    {← IO.getTaskState waiting} {← IO.hasFinished mapped}"
  let resolver ← IO.asTask do
    IO.sleep 20
    p.resolve 20
    p.resolve 30
  IO.println s!"promise {p.result?.get} {waiting.get} {mapped.get} \
    {← IO.wait mapped}"
  let _ ← IO.ofExcept resolver.get
  IO.println s!"states {← IO.getTaskState p.result?} \
    {← IO.getTaskState waiting} {← p.isResolved}"
  -- Many tasks waiting for one promise each, resolved in the opposite order.
  let promises ← (List.range 50).mapM fun _ =>
    (IO.Promise.new : BaseIO (IO.Promise Nat))
  let sums := promises.map fun p => Task.spawn fun _ => p.result!.get + 1
  for (p, i) in promises.reverse.zipIdx do
    p.resolve i
  IO.println s!"promises {sums.map Task.get}"
  -- A promise whose value is an array, updated by every task that receives
  -- it.
  let q : IO.Promise (Array Nat) ← IO.Promise.new
  let users := (List.range 16).map fun i =>
    q.result!.map fun a => (a.push i).foldl (· + ·) 0
  q.resolve (Array.range 10)
  IO.println s!"array {users.map Task.get} {q.result!.get.size}"
  -- `IO.waitAny` returns a task that has finished.
  let never : IO.Promise Nat ← IO.Promise.new
  let quick := Task.spawn fun _ => 7
  IO.println s!"waitAny {← IO.waitAny [never.result!, quick]}"
  -- `slow` runs until it is cancelled, or for 100 s otherwise.
  let started : IO.Promise Unit ← IO.Promise.new
  let slow ← IO.asTask do
    started.resolve ()
    spin 100000
  let _ ← IO.wait started.result?
  let other ← IO.asTask (pure 5)
  let first ← IO.waitAny [slow, other]
  IO.println s!"waitAny {first.toOption}"
  -- Cancellation is visible to the task, and to tasks derived from it
  -- afterwards.
  IO.println s!"running {← IO.getTaskState slow}"
  IO.cancel slow
  let ran ← IO.ofExcept slow.get
  IO.println s!"cancelled {decide (ran < 100000)} {← IO.getTaskState slow}"
  let source : IO.Promise Nat ← IO.Promise.new
  let result := source.result!
  let dependent ← BaseIO.mapTask (t := result) fun v => do
    return (v, ← IO.checkCanceled)
  IO.cancel result
  source.resolve 1
  IO.println s!"dependent {dependent.get}"
  IO.println s!"main {← IO.checkCanceled}"
  never.resolve 0
  -- Tasks of `IO` actions: results and errors.
  let ok ← IO.asTask (pure 3)
  let plain := Task.spawn fun _ => 3
  let failing ← IO.asTask (throw (IO.userError "no") : IO Nat)
  let chained ← IO.mapTask (t := plain) fun v => pure (v + 1)
  let bound ← IO.bindTask plain fun v => IO.asTask (pure (v * 10))
  let all ←
    IO.mapTasks (fun vs => pure (vs.foldl (· + ·) 0)) [plain, plain, plain]
  IO.println s!"io {ok.get.toOption} {failing.get.toOption} \
    {chained.get.toOption} {bound.get.toOption} {all.get.toOption}"
  -- Tasks with dedicated threads may all wait at the same time.
  let gate : IO.Promise Nat ← IO.Promise.new
  let blocked ← (List.range 16).mapM fun i =>
    IO.asTask (prio := .dedicated) do
      return (← IO.wait gate.result!) + i
  let pooled ← (List.range 24).mapM fun i =>
    IO.asTask do
      return (← IO.wait gate.result!) + i
  let finished ← IO.asTask (pure 1)
  let _ ← IO.wait finished
  gate.resolve 100
  let sum (ts : List (Task (Except IO.Error Nat))) :=
    (ts.map fun t => (t.get.toOption).getD 0).foldl (· + ·) 0
  IO.println s!"gate {sum blocked} {sum pooled}"
  -- A task that waited for several tasks leaves no reference to itself with
  -- those that did not finish first. The promise reachable only from its
  -- standard output is dropped, while the other task that it waited for
  -- remains alive.
  let loser : IO.Promise Unit ← IO.Promise.new
  let result ← waitEnded loser.result?
  IO.println s!"dropped {← IO.wait result}"
  loser.resolve ()
