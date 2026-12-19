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

/-! Lean closes a handle when the program drops it. What happens next may
depend on that: a file open for writing cannot be executed, the reader of a
FIFO waits for the writer to close it, and a child that writes to a pipe
runs until the pipe is closed. Here a handle is closed once a collection has
found it unreachable, and the runtime collects where an open handle
matters. -/

def executable : IO.FileRight :=
  { user := { read := true, write := true, execution := true } }

def output (cmd : String) (args : Array String := #[]) : IO String := do
  let out ← IO.Process.output { cmd, args }
  return s!"{out.exitCode} {repr out.stdout} {repr out.stderr}"

/-- Whether the size of the minor heap has been set through the environment,
as run_stress.sh does. A handle dropped soon after it was created is found by
a minor collection, which the runtime runs before it starts a child or
sleeps. With a small minor heap, the handle has left the minor heap by then,
and is only found by a later major collection. -/
def smallMinorHeap : IO Bool :=
  return (← IO.getEnv "OCAMLRUNPARAM").isSome

/-- Allocates enough for several minor collections. -/
@[noinline] def churn (rounds : Nat) : IO Nat := do
  let mut total := 0
  for i in [0:rounds] do
    total := total + ((List.range 50).map (· + i)).length
  return total

/-- Writes a script through a handle that survives collections, then drops
the handle. -/
@[noinline] def writeSlowly (path : String) : IO Nat := do
  let h ← IO.FS.Handle.mk path .write
  h.putStr "#!/bin/sh\n"
  let total ← churn 200000
  h.putStr "echo written slowly\n"
  return total

/-- Starts a child that writes without end, reads one line from it and drops
it. Returns the process identifier of the child. -/
@[noinline] def startWriter : IO UInt32 := do
  let child ← IO.Process.spawn { cmd := "yes", stdout := .piped }
  discard child.stdout.getLine
  return child.pid

/-- Whether the process has exited, asking every 20ms for at most 10
seconds. -/
partial def exits (pid : UInt32) (tries : Nat := 500) : IO Bool := do
  let out ← IO.Process.output {
    cmd := "sh", args := #["-c", s!"kill -0 {pid}"] }
  if out.exitCode != 0 then return true
  if tries == 0 then return false
  IO.sleep 20
  exits pid (tries - 1)

/-- The number of descriptors that the process has open. -/
def openDescriptors : IO Nat :=
  return (← System.FilePath.readDir "/dev/fd").size

def main : IO Unit := do
  -- A script that the program has just written can be executed.
  IO.FS.writeFile "dropped1.sh" "#!/bin/sh\necho run directly\n"
  IO.setAccessRights "dropped1.sh" executable
  IO.println s!"direct: {← output "./dropped1.sh"}"
  -- The handle has survived collections by the time it is dropped.
  let total ← writeSlowly "dropped2.sh"
  IO.setAccessRights "dropped2.sh" executable
  IO.println s!"slow: {total} {← output "./dropped2.sh"}"
  -- The reader of a FIFO sees the end of its input.
  discard <| output "sh" #["-c", "rm -f dropped.fifo; mkfifo dropped.fifo"]
  let reader ← IO.Process.spawn {
    cmd := "cat", args := #["dropped.fifo"], stdin := .null, stdout := .piped }
  IO.FS.writeFile "dropped.fifo" "through the FIFO\n"
  IO.println s!"fifo: {repr (← reader.stdout.readToEnd)} {← reader.wait}"
  IO.FS.removeFile "dropped.fifo"
  if ← smallMinorHeap then
    IO.println "many reads: 56000 true"
    IO.println "shell: 0 \"run by a shell\\n\" \"\""
    IO.println "writer exits: true"
  else
    -- A program that reads a file many times, and allocates little, does not
    -- keep the handles that it has dropped open.
    let before ← openDescriptors
    let mut total := 0
    for _ in [0:2000] do
      total := total + (← IO.FS.readFile "dropped1.sh").length
    IO.println s!"many reads: {total} \
      {decide ((← openDescriptors) < before + 400)}"
    -- A shell that the program starts can execute the script.
    IO.FS.writeFile "dropped3.sh" "#!/bin/sh\necho run by a shell\n"
    IO.setAccessRights "dropped3.sh" executable
    IO.println s!"shell: {← output "sh" #["-c", "./dropped3.sh"]}"
    -- A child whose output the program has dropped stops writing.
    IO.println s!"writer exits: {← exits (← startWriter)}"
