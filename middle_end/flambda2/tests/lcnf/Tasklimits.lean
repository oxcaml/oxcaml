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

/-! More waiting tasks than the pool has threads, with the task that releases
them queued behind them. -/

def main : IO Unit := do
  let gate : IO.Promise Nat ← IO.Promise.new
  let waiters ← (List.range 150).mapM fun i =>
    IO.asTask do
      return (← IO.wait gate.result!) + i
  let resolver ← IO.asTask (gate.resolve 1000)
  let sum := (waiters.map fun t => (t.get.toOption).getD 0).foldl (· + ·) 0
  IO.println s!"first {sum} {resolver.get.toOption.isSome}"
  -- The same, but the releasing task is queued only once the others are all
  -- waiting.
  let gate : IO.Promise Nat ← IO.Promise.new
  let waiters ← (List.range 150).mapM fun i =>
    IO.asTask do
      return (← IO.wait gate.result!) + i
  IO.sleep 200
  let resolver ← IO.asTask (gate.resolve 2000)
  let sum := (waiters.map fun t => (t.get.toOption).getD 0).foldl (· + ·) 0
  IO.println s!"second {sum} {resolver.get.toOption.isSome}"
  -- The same again, released from the main thread.
  let gate : IO.Promise Nat ← IO.Promise.new
  let waiters := (List.range 150).map fun i =>
    Task.spawn fun _ => gate.result!.get + i
  IO.sleep 200
  gate.resolve 3000
  let sum := (waiters.map Task.get).foldl (· + ·) 0
  IO.println s!"third {sum}"
