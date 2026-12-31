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

/-! Several tasks open files under a low limit on the number of descriptors,
and drop every handle. One of the tasks also starts children. The descriptors
that are open at one time never reach the limit, so no task fails, although
other tasks take the descriptors that a collection frees. The task starts a
child in one round of twenty, so that the descriptors run out between two
children. Only one task starts children, because Lean needs several
descriptors for a moment to start a child, and sixteen tasks that did so at
the same time would reach the limit. The program runs itself again under the
limit. -/

/-- Writes a file through a handle and reads it back through two others,
`rounds` times. The first task also passes a line through a child in one round
of twenty. Returns the number of wrong results. -/
def worker (id rounds : Nat) : IO Nat := do
  let mut wrong := 0
  for round in [0:rounds] do
    let path := s!"descriptorchurn.{id}"
    let line := s!"task {id} round {round}\n"
    let h ← IO.FS.Handle.mk path .write
    h.putStr line
    h.flush
    let again ← IO.FS.Handle.mk path .readWrite
    if (← again.getLine) != line then wrong := wrong + 1
    if (← IO.FS.readFile path) != line then wrong := wrong + 1
    if id == 0 && round % 20 == 0 then
      let child ← IO.Process.spawn {
        cmd := "cat", stdin := .piped, stdout := .piped }
      let (stdin, child) ← child.takeStdin
      stdin.putStr line
      stdin.flush
      if (← child.stdout.getLine) != line then wrong := wrong + 1
      child.kill
      discard child.wait
  IO.FS.removeFile s!"descriptorchurn.{id}"
  return wrong

def main (args : List String) : IO Unit := do
  if args == ["churn"] then
    let tasks ← (List.range 16).mapM fun id => IO.asTask (worker id 60)
    for task in tasks do
      match ← IO.wait task with
      | .ok wrong => IO.println s!"wrong results: {wrong}"
      | .error e => IO.println s!"error: {e}"
    return
  let app ← IO.appPath
  let again :=
    if app.fileName == some "lean" then #["--run", "Descriptorchurn.lean"]
    else #[]
  let out ← IO.Process.output {
    cmd := "sh"
    args := #["-c", "ulimit -n 64; exec \"$0\" \"$@\"", app.toString]
      ++ again ++ #["churn"] }
  IO.print out.stdout
  IO.println s!"exit code {out.exitCode} {repr out.stderr}"
