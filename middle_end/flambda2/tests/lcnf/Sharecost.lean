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

import Sharecostdefs

/-! Large values that several tasks can reach. Lean marks an object the first
time that a second thread can reach it, and does not visit it again. The time
that each part takes therefore does not depend on the size of the value. A
runtime that visited the whole value at each write to a reference, or for each
task, would take many minutes. The last part checks that references which
tasks reach through such values are still updated atomically. -/

/-- A size that the compiler cannot know. -/
@[noinline] def sized (n : Nat) (args : List String) : Nat := n + args.length

def main (args : List String) : IO Unit := do
  let count := sized 300000 args
  -- A list that grows in a reference made by `initialize`.
  for i in [0:count] do
    globalList.modify (i :: ·)
  IO.println s!"global list {(← globalList.get).length}"
  -- The same in a reference that a task has captured.
  let seen ← IO.mkRef ([] : List Nat)
  let reader ← IO.asTask seen.get
  IO.println s!"captured list {(← IO.ofExcept reader.get).length}"
  for i in [0:count] do
    seen.modify (i :: ·)
  IO.println s!"captured list {(← seen.get).length}"
  -- One list of an array of lists.
  globalLists.set ((Array.range 1000).map fun i => List.range (i % 50))
  for i in [0:count / 10] do
    globalLists.modify fun lists => lists.modify (i % 1000) (i :: ·)
  IO.println s!"lists {(← globalLists.get).foldl (· + ·.length) 0}"
  -- Tasks that capture one large list, tasks that return it, a chain of
  -- tasks mapped over it, and promises resolved with it.
  let big := List.range (sized 2000000 args)
  let tasks := (List.range 1000).map fun i =>
    Task.spawn fun _ => big[5]! + i
  IO.println s!"captured {(tasks.map Task.get).foldl (· + ·) 0}"
  let tasks := (List.range 1000).map fun _ => Task.spawn fun _ => big
  IO.println s!"returned {(tasks.map (·.get[5]!)).foldl (· + ·) 0}"
  let chain := (List.range 1000).foldl (fun task _ => task.map id)
    (Task.spawn fun _ => big)
  IO.println s!"mapped {chain.get.length}"
  let mut resolved := 0
  for _ in [0:1000] do
    let promise ← IO.Promise.new
    promise.resolve big
    resolved := resolved + ((promise.result?.get.map (·[5]!)).getD 0)
  IO.println s!"resolved {resolved}"
  -- References that tasks reach through a value in a global reference, the
  -- value of a promise, the value of a thunk and the result of another
  -- task. No update may be lost.
  let viaGlobal ← IO.mkRef 0
  globalCells.set [viaGlobal]
  let viaPromise ← IO.mkRef 0
  let promise : IO.Promise (List (IO.Ref Nat)) ← IO.Promise.new
  let viaThunk ← IO.mkRef 0
  let thunk := Thunk.mk fun _ => [viaThunk]
  let maker ← IO.asTask do return [← IO.mkRef 0]
  let tasks ← (List.range 16).mapM fun _ => IO.asTask do
    let cells := (← globalCells.get) ++ promise.result?.get.getD [] ++
      thunk.get ++ (← IO.ofExcept maker.get)
    for _ in [0:1000] do
      for cell in cells do
        cell.modify (· + 1)
  promise.resolve [viaPromise]
  for task in tasks do
    IO.ofExcept task.get
  let made ← (← IO.ofExcept maker.get).mapM (·.get)
  IO.println s!"cells {← viaGlobal.get} {← viaPromise.get} \
    {← viaThunk.get} {made}"
