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

/-! A task starts a child while the flush of standard output that precedes
the start of another child waits. The program runs itself again with its
standard output on a pipe, which it does not read at first. In that program
a task writes more to standard output than a pipe contains, and so waits in
the write. A second task then starts a child that inherits standard input.
Standard output is flushed before such a child is started, and the flush
waits for the write. The main task then starts a child with no standard
input, and creates a file once that child has exited. The first program
reads the pipe only once the file exists. -/

/-- What the program does when it is run again. It creates the file `started`
once it has started a child while another start waits. -/
def child (started : String) : IO Unit := do
  let writer ← IO.asTask (prio := .dedicated) do
    let block := "".pushn 'x' 1000
    for _ in [0:2000] do
      IO.print block
  -- Until the writer waits for the pipe.
  IO.sleep 200
  let flusher ← IO.asTask (prio := .dedicated) do
    let child ← IO.Process.spawn { cmd := "true" }
    child.wait
  -- Until the flush waits for the writer.
  IO.sleep 200
  let other ← IO.Process.spawn {
    cmd := "true", stdin := .null, stdout := .null, stderr := .null }
  discard other.wait
  IO.FS.writeFile started ""
  discard <| IO.ofExcept (← IO.wait writer)
  discard <| IO.ofExcept (← IO.wait flusher)

def main (args : List String) : IO Unit := do
  if let [started] := args then
    child started
    return
  let started : System.FilePath := "spawnflush.started"
  if ← started.pathExists then IO.FS.removeFile started
  let app ← IO.appPath
  let again :=
    if app.fileName == some "lean" then #["--run", "Spawnflush.lean"]
    else #[]
  let child ← IO.Process.spawn {
    cmd := app.toString, args := again ++ #[started.toString],
    stdin := .null, stdout := .piped }
  -- If no child can be started during the flush, the file only appears once
  -- the pipe is read.
  let mut waits := 0
  while !(← started.pathExists) && waits < 1000 do
    IO.sleep 10
    waits := waits + 1
  IO.println s!"a child was started during the flush: {← started.pathExists}"
  let output ← child.stdout.readToEnd
  IO.println s!"output: {output.length} bytes, status {← child.wait}"
  IO.FS.removeFile started
