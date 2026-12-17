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

/-! Each thread has an identifier of its own. -/

def main : IO Unit := do
  let here ← IO.getTID
  -- The four tasks are all running before any of them ends.
  let running ← IO.mkRef 0
  let gate : IO.Promise Unit ← IO.Promise.new
  let tasks ← (List.range 4).mapM fun _ => IO.asTask (prio := .dedicated) do
    let tid ← IO.getTID
    running.modify (· + 1)
    let _ ← IO.wait gate.result?
    return (tid, ← IO.getTID)
  while (← running.get) < 4 do
    IO.sleep 1
  gate.resolve ()
  let ids := tasks.filterMap fun t => t.get.toOption
  IO.println s!"{ids.length} {ids.all fun (a, b) => a == b && a != here} \
    {(ids.map (·.1)).eraseDups.length} {here == (← IO.getTID)}"
