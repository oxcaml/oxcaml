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

/-! The signals of a child process. A program started with SIGCHLD ignored
can still wait for its children. A child starts with the default action for
every signal, whatever the program ignores. The program runs itself again
from a shell that ignores some signals. -/

/-- The lines of /proc/self/status, where there is one, that list the signals
that a new process ignores and blocks. -/
def signals : IO String := do
  let out ← IO.Process.output {
    cmd := "grep", args := #["^Sig\\(Ign\\|Blk\\):", "/proc/self/status"] }
  return (out.stdout.replace "\t" " ").replace "\n" "; "

def main (args : List String) : IO Unit := do
  match args with
  | ["wait"] =>
    let out ← IO.Process.output { cmd := "echo", args := #["a child"] }
    IO.println s!"output: {out.exitCode} {repr out.stdout}"
    let child ← IO.Process.spawn { cmd := "sh", args := #["-c", "exit 7"] }
    IO.println s!"wait: {← child.wait}"
  | ["signals"] => IO.println s!"signals: {← signals}"
  | _ =>
    let app ← IO.appPath
    let again :=
      if app.fileName == some "lean" then #["--run", "Childsignals.lean"]
      else #[]
    for (ignored, what) in [("CHLD", "wait"), ("INT HUP TERM USR2", "signals")]
    do
      let out ← IO.Process.output {
        cmd := "sh"
        args := #["-c", s!"trap '' {ignored}; exec \"$0\" \"$@\"",
          app.toString] ++ again ++ #[what] }
      IO.print out.stdout
      IO.println s!"exit code {out.exitCode} {repr out.stderr}"
