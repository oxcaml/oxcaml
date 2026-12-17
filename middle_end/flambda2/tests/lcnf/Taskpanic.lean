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

/-! An internal panic of the runtime in a task ends the program with status 1,
after printing on standard error what Taskpanic.stderr.expected says, as on
the main thread: it is not the failure of the task, and the program does not
go on. -/

@[noinline] def pow (exponent : Nat) : Nat := 2 ^ exponent

def main : IO Unit := do
  IO.println "before"
  -- Not a constant, which the compiler could compute.
  let exponent ← IO.mkRef (2 ^ 32)
  let task ← IO.asTask (prio := .dedicated) do
    IO.println s!"not reached: {pow (← exponent.get)}"
  while !(← IO.hasFinished task) do IO.sleep 1
  IO.println "not reached either"
