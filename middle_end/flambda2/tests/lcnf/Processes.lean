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

/-! Child processes, with commands that every POSIX system has. -/

def describe : IO.Error → String
  | .noFileOrDirectory f c d => s!"noFileOrDirectory {f} {c} {d}"
  | .inappropriateType f c d => s!"inappropriateType {f} {c} {d}"
  | .permissionDenied f c d => s!"permissionDenied {f} {c} {d}"
  | .invalidArgument f c d => s!"invalidArgument {f} {c} {d}"
  | .userError s => s!"userError {s}"
  | e => s!"other: {e}"

def attempt (name : String) (x : IO String) : IO Unit := do
  try IO.println s!"{name}: {← x}"
  catch e => IO.println s!"{name}: error {describe e}"

def report (name : String) (args : IO.Process.SpawnArgs)
    (input? : Option String := none) : IO Unit :=
  attempt name do
    let out ← IO.Process.output args input?
    pure s!"{out.exitCode} {repr out.stdout} {repr out.stderr}"

def main : IO Unit := do
  report "echo" { cmd := "echo", args := #["hello", "world"] }
  report "cat" { cmd := "cat" } (some "from stdin\nline two\n")
  report "cat nothing" { cmd := "cat" } (some "")
  report "failing" { cmd := "sh", args := #["-c", "echo oops >&2; exit 3"] }
  report "false" { cmd := "false" }
  report "env" { cmd := "sh", args := #["-c", "echo \"$PROCESSES_VAR\""],
                 env := #[("PROCESSES_VAR", some "set")] }
  report "unset" { cmd := "sh", args := #["-c", "echo \"${HOME-unset}\""],
                   env := #[("HOME", none)] }
  report "no env" { cmd := "/bin/sh", args := #["-c", "echo \"${HOME-none}\""],
                    inheritEnv := false }
  report "cwd" { cmd := "pwd", cwd := some "/" }
  report "missing" { cmd := "processes_no_such_command" }
  report "missing cwd" { cmd := "pwd", cwd := some "processes_no_such_dir" }
  report "nul" { cmd := "echo", args := #["a\x00b"] }
  attempt "run"
    (IO.Process.run { cmd := "printf", args := #["%s-%s", "a", "b"] })
  attempt "run failing" (IO.Process.run { cmd := "false" })
  -- Writing to a child and reading its output through its pipes.
  let child ← IO.Process.spawn
    { cmd := "cat", stdin := .piped, stdout := .piped, stderr := .null }
  let (stdin, child) ← child.takeStdin
  stdin.putStr "streamed\n"
  stdin.flush
  let out ← child.stdout.readToEnd
  IO.println s!"streamed {repr out} {← child.wait} {← child.tryWait}"
  -- Exit codes and signals.
  let child ← IO.Process.spawn { cmd := "sleep", args := #["10"] }
  IO.println s!"running {← child.tryWait} {decide (child.pid > 0)}"
  child.kill
  IO.println s!"terminated {← child.wait}"
  child.kill
  IO.println "killed again"
  let child ← IO.Process.spawn
    { cmd := "sleep", args := #["10"], setsid := true }
  child.kill (force := true)
  IO.println s!"killed {← child.wait}"
  let child ← IO.Process.spawn
    { cmd := "sh", args := #["-c", "exit 7"], stdout := .null }
  IO.println s!"exit {← child.wait} {← child.wait}"
  IO.println s!"pid {decide ((← IO.Process.getPID) > 0)}"
  IO.println s!"tid {decide ((← IO.getTID) > 0)}"
