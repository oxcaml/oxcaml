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

/-! Promises that are dropped without being resolved have the result `none`,
wherever the promise was created and whichever task waits for it. -/

def dropped : BaseIO (Task (Option Nat)) := do
  let p : IO.Promise Nat ← IO.Promise.new
  return p.result?

def main : IO Unit := do
  -- Dropped where it was created.
  let r ← dropped
  IO.println s!"main: {r.get}"
  -- Dropped by a task, with the main thread waiting.
  let t ← IO.asTask dropped
  let r ← IO.ofExcept t.get
  IO.println s!"task: {r.get}"
  -- The same, but the tasks waited for depend on the promise.
  let t ← IO.asTask dropped
  let r ← IO.ofExcept t.get
  let mapped := r.map fun v => v.getD 7 + 1
  let bound ← BaseIO.bindTask mapped fun v => BaseIO.asTask (pure (v * 2))
  IO.println s!"dependents: {bound.get} {mapped.get}"
  -- Dropped by one task while another waits for it.
  let made ← IO.asTask dropped
  let waiting ← IO.asTask do
    let r ← IO.ofExcept made.get
    return (← IO.wait r).isNone
  IO.println s!"waiting task: {waiting.get.toOption}"
  -- Many of them, created by many tasks.
  let makers ← (List.range 40).mapM fun _ => IO.asTask dropped
  let results ← makers.mapM fun t => IO.ofExcept t.get
  IO.println s!"many: {(results.filter fun r => r.get.isNone).length}"
  -- A promise that is resolved is not affected.
  let t ← IO.asTask do
    let p : IO.Promise Nat ← IO.Promise.new
    p.resolve 3
    return p.result?
  let r ← IO.ofExcept t.get
  IO.println s!"resolved: {r.get}"
