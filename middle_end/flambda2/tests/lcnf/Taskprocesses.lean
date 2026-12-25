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

/-! Child processes started by several tasks at once. -/

def echo (i j : Nat) : IO String := do
  let out ← IO.Process.output { cmd := "echo", args := #[s!"{i}-{j}"] }
  return out.stdout.trimAscii.toString

/-- A child with all three streams piped, which does not read its input. -/
def piped (i j : Nat) : IO String := do
  let script := s!"echo {i}+{j}; echo e{j} >&2; exit {j % 4}"
  let child ← IO.Process.spawn
    { cmd := "sh", args := #["-c", script],
      stdin := .piped, stdout := .piped, stderr := .piped }
  let out ← child.stdout.readToEnd
  let err ← child.stderr.readToEnd
  let code ← child.wait
  return s!"{out.trimAscii}:{err.trimAscii}:{code}"

def main : IO Unit := do
  let tasks ← (List.range 8).mapM fun i =>
    IO.asTask (prio := .dedicated) do
      let mut lines : Array String := #[]
      for j in [0:12] do
        lines := lines.push (← echo i j)
        lines := lines.push (← piped i j)
        let missing ←
          (IO.Process.output { cmd := "taskprocesses_no_such" }).toBaseIO
        lines := lines.push
          (if missing.toOption.isSome then "ran" else "missing")
      return lines
  for t in tasks do
    let lines ← IO.ofExcept t.get
    IO.println (" ".intercalate lines.toList)
