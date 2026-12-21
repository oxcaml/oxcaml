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

/-! Eight tasks each open a file at the same time, when the main thread has
dropped as many handles as it could open. Prints the number of tasks that
fail, over ten rounds. -/

/-- Opens as many handles as it can, and drops them when it returns. -/
@[noinline] def acquire : IO Unit := do
  let mut keep := #[]
  repeat
    try keep := keep.push (← IO.FS.Handle.mk "/dev/null" .read)
    catch _ => break
  for h in keep do h.flush

/-- How many of 8 tasks fail to open a file once [acquire] has returned. -/
def round : IO Nat := do
  let go ← IO.mkRef false
  let tasks ← (List.range 8).mapM fun _ => IO.asTask (prio := .dedicated) do
    while !(← go.get) do IO.sleep 1
    (← IO.FS.Handle.mk "/dev/null" .readWrite).flush
  acquire
  go.set true
  let results ← tasks.mapM fun t => IO.wait t
  return (results.filter fun r => r.toOption.isNone).length

def main : IO Unit := do
  let mut failed := 0
  for _ in [0:10] do failed := failed + (← round)
  IO.println s!"failed: {failed}"
