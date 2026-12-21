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

/-! The main thread starts 28 children and drops their pipes. A task then
starts a child while the main thread sleeps. -/

@[noinline] def runOne : IO Unit := do
  let out ← IO.Process.output { cmd := "true" }
  unless out.exitCode == 0 do throw <| IO.userError "child failed"

def main : IO Unit := do
  let start ← IO.mkRef false
  let t ← IO.asTask (prio := .dedicated) do
    while !(← start.get) do IO.sleep 1
    IO.sleep 40
    runOne
  for _ in [0:28] do runOne
  start.set true
  IO.sleep 500
  IO.ofExcept (← IO.wait t)
  IO.println "done"
