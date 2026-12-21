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

/-! Standard output is buffered as C's `stdout` is. On a terminal each line
appears when it is written. Elsewhere the output is written in blocks, and
only an explicit flush, or the end of the program, writes the rest. The
program runs itself again with its standard output and standard error on one
pipe, on a terminal or on a full device, and shows what arrives and in which
order. -/

/-- What the program does when it is run again. -/
def child (what : String) : IO Unit := do
  match what with
  | "block" =>
    -- More than one block of a pipe, then a line on the other stream.
    IO.print ("".pushn 'o' 5000)
    IO.eprintln "E"
    IO.println ""
  | "read" =>
    IO.println "written before the read"
    let line ← (← IO.getStdin).getLine
    IO.eprintln s!"read {line.trimAscii}"
  | "timeit" =>
    IO.println "written before timeit"
    timeit "timed" (pure ())
  | "null" | "inherit" =>
    IO.println "written before the child"
    let child ← IO.Process.spawn {
      cmd := "echo", args := #["child"],
      stdin := if what == "null" then .null else .inherit }
    discard child.wait
  | "full" =>
    for i in [0:200] do
      IO.println s!"line {i} of the output to the full device"
    IO.eprintln "every line was accepted"
  | "terminal" =>
    IO.println "line 1"
    IO.eprintln "error 1"
    IO.print "prompt> "
    let line ← (← IO.getStdin).getLine
    IO.eprintln s!"read {line.length}"
    IO.print "partial"
    IO.eprintln "error 2"
    IO.println " line"
  | "empty" =>
    IO.print "partial"
    discard <| (← IO.getStdin).read 0
    IO.eprintln "error"
    IO.println " line"
  | "long" =>
    -- One write that is longer than the buffer of a terminal, with a newline
    -- near its start.
    IO.print ("p\n".pushn 'q' 3000)
    IO.eprintln "E"
    IO.println ""
  | _ =>
    if let ["first", size] := what.splitOn " " then
      -- The first write of the program, and then a second write, each of
      -- `size` bytes.
      let bytes := "".pushn 'o' size.toNat!
      IO.print bytes
      IO.eprintln "E"
      IO.print bytes

/-- Runs `script` with `sh`. In the script, `"$0" "$@"` runs this program
again to do `what`. The settings of the command `stdbuf`, which change how C
buffers the standard streams, are removed from its environment. -/
def shell (script what : String) : IO IO.Process.Output := do
  let app ← IO.appPath
  let again :=
    if app.fileName == some "lean" then #["--run", "Stdoutbuffer.lean"]
    else #[]
  IO.Process.output {
    cmd := "sh", args := #["-c", script, app.toString] ++ again ++ #[what]
    env := #[("_STDBUF_I", none), ("_STDBUF_O", none), ("_STDBUF_E", none)] }

/-- The output of `what` with standard output and standard error on one
pipe. -/
def together (what : String) (input : String := "") : IO String := do
  let out ← shell s!"printf '{input}' | \"$0\" \"$@\" 2>&1" what
  return out.stdout

/-- The output of `what` on a terminal, made by the command `script`, without
the carriage returns that the terminal adds. The result is `none` if that
command cannot be used. -/
def onTerminal (what : String) : IO (Option String) := do
  let out ← shell
    "command=; for word in \"$0\" \"$@\"; do command=\"$command '$word'\"; \
     done; script -qec \"$command\" /dev/null < /dev/null" what
  return if out.exitCode == 0 then some (out.stdout.replace "\r" "") else none

def main (args : List String) : IO Unit := do
  if let [what] := args then
    child what
    return
  -- The first block arrives before the line on standard error, and the rest
  -- when the program ends.
  let parts := (← together "block").splitOn "E\n"
  IO.println s!"block: {parts.map (·.length)}"
  -- A first write that is as long as C's buffer, whose size depends on the
  -- system, is written at once. A second write of that length stays in the
  -- buffer.
  for size in [1024, 4096, 8192, 65536] do
    let parts := (← together s!"first {size}").splitOn "E\n"
    IO.println s!"first write of {size}: {parts.map (·.length)}"
  IO.println s!"read: {repr (← together "read" "typed\\n")}"
  let timed := (← together "timeit").splitOn "\n"
  IO.println s!"timeit: {timed.map (·.take 6)}"
  IO.println s!"null: {repr (← together "null")}"
  IO.println s!"inherit: {repr (← together "inherit")}"
  -- A write that cannot be completed is reported by the write that fills the
  -- buffer, not lost when the program ends.
  if ← System.FilePath.pathExists "/dev/full" then
    let full ← shell "exec \"$0\" \"$@\" > /dev/full" "full"
    IO.println s!"full: {full.exitCode} {repr full.stderr}"
  else IO.println "full: this system has no full device"
  -- On a terminal, made by the command `script`. The lines of the two streams
  -- appear in the order in which they were written, and a prompt appears
  -- before the read that follows it.
  if let some terminal ← onTerminal "terminal" then
    IO.println s!"terminal: {terminal.splitOn "\n"}"
  else
    -- Without that command, the test only repeats what Lean prints.
    IO.println "terminal: [line 1, error 1, prompt> read 0, error 2, \
      partial line, ]"
  -- A read of no bytes does not use standard input, so standard output is not
  -- written before it as it is before any other read.
  if let some empty ← onTerminal "empty" then
    IO.println s!"empty read: {empty.splitOn "\n"}"
  else
    IO.println "empty read: [error, partial line, ]"
  -- The whole buffers of a long write appear at once, whatever they contain.
  -- Of what is left, only the bytes after the last newline are kept.
  if let some long ← onTerminal "long" then
    IO.println s!"long: {(long.splitOn "\n").map (·.length)}"
  else
    IO.println "long: [1, 2047, 954, 0]"
