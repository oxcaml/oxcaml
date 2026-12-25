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

/-! The main thread opens 55 file handles and drops them. A task then starts
a child while the main thread sleeps. -/

@[noinline] def readOnce : IO Unit := discard <| IO.FS.readFile "across.txt"

def main : IO Unit := do
  IO.FS.writeFile "across.txt" "small"
  let start ← IO.mkRef false
  let t ← IO.asTask (prio := .dedicated) do
    while !(← start.get) do IO.sleep 1
    IO.sleep 40
    let result ← IO.Process.output { cmd := "true" }
    IO.println s!"child: {result.exitCode}"
  for _ in [0:55] do readOnce
  start.set true
  IO.sleep 500
  IO.ofExcept (← IO.wait t)
