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

/-! The environment of a child process. A variable that the program changes
keeps its place among the variables that the child inherits, a new variable
comes last, and a removed variable is absent. The program runs itself again
with three variables added to its environment, and then runs `env` with
changes to them. -/

def lines (output : String) : List String :=
  (output.splitOn "\n").filter (·.startsWith "LEAN_TEST_ENV_")

def main (args : List String) : IO Unit := do
  if args == ["changes"] then
    let out ← IO.Process.output {
      cmd := "env"
      env := #[("LEAN_TEST_ENV_B", some "changed"),
        ("LEAN_TEST_ENV_NEW", some "new"), ("LEAN_TEST_ENV_C", none),
        ("LEAN_TEST_ENV_A", some "changed too")] }
    IO.println (lines out.stdout)
    return
  let app ← IO.appPath
  let again :=
    if app.fileName == some "lean" then #["--run", "Childenv.lean"] else #[]
  let out ← IO.Process.output {
    cmd := app.toString
    args := again ++ #["changes"]
    env := #[("LEAN_TEST_ENV_A", some "a"), ("LEAN_TEST_ENV_B", some "b"),
      ("LEAN_TEST_ENV_C", some "c"), ("LEAN_TEST_ENV_D", some "d")] }
  IO.print out.stdout
  IO.println s!"exit code {out.exitCode} {repr out.stderr}"
