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

/-! A child process that reads its standard input to the end sees the end once
the handle that `takeStdin` gave has been dropped. -/

def feed (child : IO.Process.Child { stdin := .piped, stdout := .null })
    (text : String) :
    IO (IO.Process.Child { stdin := .null, stdout := .null }) := do
  let (stdin, child) ← child.takeStdin
  stdin.putStr text
  stdin.flush
  return child

/-- A child that has written the start of a line and then waits for the end
of its input, whose handle has been dropped, before it writes the rest: the
read that already has the start is the one that has to let the child see the
end. -/
def partialLine : IO String := do
  let child ← IO.Process.spawn {
    cmd := "sh",
    args := #["-c", "printf 'ready\\nx'; cat > /dev/null; echo y"],
    stdin := .piped, stdout := .piped }
  let (_, child) ← child.takeStdin
  -- Once this line has been read, the start of the next has been written.
  let ready ← child.stdout.getLine
  return ready ++ (← child.stdout.getLine)

/-- Asks whether a child has exited, every 5ms, for at most 10 seconds. -/
partial def pollExit
    (child : IO.Process.Child { stdin := .null, stdout := .null })
    (tries : Nat := 2000) : IO String := do
  match ← child.tryWait with
  | some code => return s!"{code}"
  | none =>
    if tries == 0 then
      child.kill
      return "still running"
    IO.sleep 5
    pollExit child (tries - 1)

/-- A child that waits a while for a line on its standard input, and exits
with 0 if none comes, or 42 at the end of its input: the pipe stays open for
as long as the program waits for the child, which holds its handle. -/
@[noinline] def waitHoldingInput : IO UInt32 := do
  let child ← IO.Process.spawn {
    cmd := "bash",
    args := #["-c",
      "read -t 0.4 x; case $? in 1) exit 42;; 142) exit 0;; *) exit 2;; esac"],
    stdin := .piped }
  child.wait

def main : IO Unit := do
  let child ←
    IO.Process.spawn { cmd := "cat", stdin := .piped, stdout := .null }
  let child ← feed child "hello\n"
  IO.println s!"cat: {← child.wait}"
  -- The same from a task, which is not where the child was made.
  let child ←
    IO.Process.spawn { cmd := "cat", stdin := .piped, stdout := .null }
  let fed ← IO.asTask (prio := .dedicated) (feed child "hello\n")
  let child ← IO.ofExcept fed.get
  IO.println s!"task: {← child.wait}"
  -- Dropped while another task already waits for the child.
  let child ←
    IO.Process.spawn { cmd := "cat", stdin := .piped, stdout := .null }
  let (stdin, child) ← child.takeStdin
  let waiting ← IO.asTask (prio := .dedicated) child.wait
  IO.sleep 100
  stdin.putStr "hello\n"
  stdin.flush
  IO.println s!"waiting: {(← IO.wait waiting).toOption}"
  IO.println s!"partial line: {repr (← partialLine)}"
  -- Asked for with tryWait, again and again.
  let child ←
    IO.Process.spawn { cmd := "cat", stdin := .piped, stdout := .null }
  let child ← feed child "hello\n"
  IO.println s!"polled: {← pollExit child}"
  IO.println s!"held input: {← waitHoldingInput}"
