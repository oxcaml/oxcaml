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

/-! Chains of waiting tasks, more of them than the pool has threads, with the
task that releases them all queued last. A waiting task must not hold on to
its thread while the tasks that it waits for need one. -/

def total (tasks : List (Task (Except IO.Error Nat))) : Nat :=
  (tasks.map fun t => (t.get.toOption).getD 0).foldl (· + ·) 0

def main : IO Unit := do
  -- Tasks waiting for a promise, and tasks waiting for each of those.
  let gate : IO.Promise Nat ← IO.Promise.new
  let waiters ← (List.range 120).mapM fun i =>
    IO.asTask do
      return (← IO.wait gate.result!) + i
  let second ← waiters.mapM fun w =>
    IO.asTask do
      return (← IO.ofExcept (← IO.wait w)) * 2
  let third ← second.mapM fun w =>
    IO.asTask do
      return (← IO.ofExcept (← IO.wait w)) + 1
  let resolver ← IO.asTask (gate.resolve 1000)
  IO.println s!"io {total third} {total second} {total waiters} \
    {resolver.get.toOption.isSome}"
  -- The same in pure code, with several tasks waiting for each one.
  let gate : IO.Promise Nat ← IO.Promise.new
  let waiters := (List.range 120).map fun i =>
    Task.spawn fun _ => gate.result!.get + i
  let second := waiters.flatMap fun w =>
    (List.range 3).map fun j => Task.spawn fun _ => w.get * 10 + j
  let resolver ← IO.asTask (gate.resolve 2000)
  let sum := (second.map Task.get).foldl (· + ·) 0
  IO.println s!"pure {sum} {resolver.get.toOption.isSome}"
  -- Each task waits for the one created before it.
  let gate : IO.Promise Nat ← IO.Promise.new
  let first := Task.spawn fun _ => gate.result!.get
  let chain := (List.range 300).foldl
    (fun (ts : List (Task Nat)) _ =>
      match ts with
      | [] => []
      | t :: _ => (Task.spawn fun _ => t.get + 1) :: ts)
    [first]
  let resolver ← IO.asTask (gate.resolve 3000)
  IO.println s!"chain {chain.map Task.get |>.take 3} {chain.length} \
    {resolver.get.toOption.isSome}"
