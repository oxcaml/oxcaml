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

import Initfailsdefs

/-! An initialiser of an imported module fails. The program reports the error
as an exception that `main` does not catch, and exits with status 1. The
program runs itself again with the environment variable that makes the
initialiser fail. When Lean interprets the program, the error is instead
reported by the import, with different wording and on standard output. -/

def main : IO Unit := do
  if (← IO.getEnv "LEAN_TEST_INIT_FAILS").isSome then
    IO.println s!"main must not run: {← started.get} {failed}"
    return
  let app ← IO.appPath
  let interpreted := app.fileName == some "lean"
  let out ← IO.Process.output {
    cmd := app.toString
    args := if interpreted then #["--run", "Initfails.lean"] else #[]
    env := #[("LEAN_TEST_INIT_FAILS", some "1")] }
  for line in out.stdout.splitOn "\n" do
    if line.startsWith "the " then IO.println s!"child: {line}"
  IO.println s!"exit code: {out.exitCode}"
  let expected := "uncaught exception: the initialiser failed\n"
  IO.println s!"reported: {interpreted || out.stderr == expected}"
  IO.println s!"here: {← started.get} {failed}"
