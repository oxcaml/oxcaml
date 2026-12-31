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

/-! A dedicated task runs in its own thread, even when another task waits for
it before that thread has started. -/

/-- Starts a dedicated task, waits for it immediately and returns whether it
ran in a thread other than that of the caller. -/
def ranElsewhere : BaseIO Bool := do
  let dedicated ← BaseIO.asTask (prio := .dedicated) IO.getTID
  let thread ← IO.wait dedicated
  return thread != (← IO.getTID)

def main : IO Unit := do
  IO.println s!"main: {← ranElsewhere}"
  let pooled ← BaseIO.asTask ranElsewhere
  IO.println s!"pool: {← IO.wait pooled}"
  -- Many at once, each waited for by a task of the pool.
  let tasks ← (List.range 20).mapM fun _ => BaseIO.asTask ranElsewhere
  IO.println s!"many: {tasks.all Task.get}"
