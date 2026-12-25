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

/-! Tasks: many of them, mapped and bound, with every kind of priority, and
tasks that wait for tasks. -/

def fib : Nat → Nat
  | 0 => 0
  | 1 => 1
  | n + 2 => fib (n + 1) + fib n

/-- Every call above the threshold waits for two tasks that it starts. -/
partial def parFib (n : Nat) : Nat :=
  if n < 10 then fib n
  else
    let a := Task.spawn fun _ => parFib (n - 1)
    let b := Task.spawn fun _ => parFib (n - 2)
    a.get + b.get

/-- Keeps a worker busy until `stop` is set. -/
@[noinline] def occupy (stop : IO.Ref Bool) : BaseIO Unit := do
  while !(← stop.get) do
    IO.sleep 1

structure Point where
  x : Nat
  y : Nat
  name : String

def main : IO Unit := do
  let tasks := (List.range 500).map fun i => Task.spawn fun _ => fib (i % 22)
  IO.println s!"sum {(tasks.map Task.get).foldl (· + ·) 0}"
  IO.println s!"parFib {parFib 22}"
  -- Chains of tasks that depend on one another.
  let first := Task.spawn fun _ => fib 20
  let mapped := (List.range 300).foldl (fun t i => t.map (· + i)) first
  let mappedSync :=
    (List.range 300).foldl (fun t i => t.map (sync := true) (· + i)) first
  IO.println s!"map {mapped.get} {mappedSync.get}"
  let bound := (List.range 100).foldl
    (fun t i => t.bind fun v => Task.spawn fun _ => v + fib (i % 15))
    (Task.pure 0)
  let boundSync := (List.range 100).foldl
    (fun t i => t.bind (sync := true) fun v => Task.pure (v + i))
    first
  IO.println s!"bind {bound.get} {boundSync.get}"
  -- Priorities, including tasks with dedicated threads.
  let dedicated := (List.range 8).map fun i =>
    Task.spawn (prio := .dedicated) fun _ => fib (15 + i)
  let urgent := (List.range 8).map fun i =>
    Task.spawn (prio := .max) fun _ => fib (10 + i)
  let lazyOnes := (List.range 8).map fun i =>
    Task.spawn (prio := .default) fun _ => fib i
  IO.println s!"priorities {dedicated.map Task.get} {urgent.map Task.get} \
    {lazyOnes.map Task.get}"
  -- Values of all sorts cross between threads.
  let strings := (List.range 20).map fun i =>
    Task.spawn fun _ => String.join ((List.range i).map toString)
  IO.println s!"strings {strings.map Task.get}"
  let big := Task.spawn fun _ => 2 ^ 200 + 1
  let point := big.map fun n =>
    { x := n % 1000, y := 7, name := s!"p{n % 10}" : Point }
  IO.println s!"big {big.get} {point.get.x} {point.get.y} {point.get.name}"
  let floats := (List.range 5).map fun i =>
    Task.spawn fun _ => Float.sqrt i.toFloat
  IO.println s!"floats {floats.map Task.get}"
  let nested := Task.spawn fun _ =>
    (List.range 10).map fun i => Task.spawn fun _ => i * i
  IO.println s!"nested {nested.get.map Task.get}"
  -- A closure that captures a task, and a task of tasks.
  let total := Task.spawn fun _ => (tasks.map Task.get).foldl (· + ·) 0
  IO.println s!"total {total.get}"
  let joined := Task.mapList (fun xs => xs.foldl (· + ·) 0) (tasks.take 50)
  IO.println s!"mapList {joined.get}"
  -- A task that waits for another that no worker has started may run that
  -- task itself. The task run in this way still starts with no redirected
  -- streams, unless it is synchronous. As in Lean, a synchronous task runs
  -- with the streams of the code that resolves its promise. More tasks than
  -- there are workers keep all the workers busy for a while.
  let stop ← IO.mkRef false
  let busy ← (List.range 100).mapM fun _ =>
    BaseIO.asTask (prio := .max) (occupy stop)
  let stopper ← BaseIO.asTask (prio := .dedicated) do
    IO.sleep 200
    stop.set true
  let (out, _) ← IO.FS.withIsolatedStreams (m := IO) do
    let printer ← IO.asTask (IO.println "pooled")
    discard <| IO.wait printer
    let p : IO.Promise Unit ← IO.Promise.new
    let echo ← IO.mapTask (sync := true) (fun _ => IO.println "sync") p.result?
    p.resolve ()
    discard <| IO.wait echo
  for t in busy do
    IO.wait t
  IO.wait stopper
  IO.println s!"isolated {repr out}"
