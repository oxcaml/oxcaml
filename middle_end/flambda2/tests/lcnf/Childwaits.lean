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

/-! Several threads may wait for the same child process, and each receives its
exit status. -/

/-- Runs threads that wait for a child concurrently with threads that signal
it. All the waiting threads receive the same exit code, and signalling a
child that has exited has no effect. Returns the distinct codes of all the
rounds, and whether every wait in each round received the same code. -/
def waitAndKill (args : IO.Process.SpawnArgs) (force : Bool) (rounds : Nat) :
    IO (List UInt32 × Bool) := do
  let mut codes : List UInt32 := []
  let mut agreed := true
  for _ in [0:rounds] do
    let child ← IO.Process.spawn args
    let tasks ← (List.range 8).mapM fun i =>
      IO.asTask (prio := .dedicated) do
        if i % 2 == 0 then child.wait
        else do child.kill force; return 0
    let mut round : List UInt32 := []
    for (task, i) in tasks.zipIdx do
      let code ← IO.ofExcept task.get
      if i % 2 == 0 then round := code :: round
    child.kill force
    round := (← child.wait) :: round
    if round.eraseDups.length != 1 then agreed := false
    for code in round do
      if !codes.contains code then codes := codes ++ [code]
  return (codes, agreed)

/-- A child that writes after a delay to a pipe that nothing reads until the
child has exited. The pipe stays open while the program waits. The program
reaps the child while a file lock is held. -/
@[noinline] def waitForWriter (poll : Bool) : IO UInt32 := do
  let child ← IO.Process.spawn {
    cmd := "sh", args := #["-c", "sleep 0.12; echo result"],
    stdout := .piped }
  if poll then
    repeat
      if let some code ← child.tryWait then return code
      IO.sleep 5
    return 0
  else child.wait

def main : IO Unit := do
  let child ←
    IO.Process.spawn { cmd := "sh", args := #["-c", "sleep 0.3; exit 3"] }
  let waits ← (List.range 6).mapM fun _ =>
    IO.asTask (prio := .dedicated) child.wait
  IO.println s!"dedicated: {waits.map fun t => t.get.toOption}"
  IO.println s!"again: {← child.wait} {← child.tryWait}"
  -- A child that exits once it has read a line, which is written only after
  -- the call to `tryWait`.
  let child ← IO.Process.spawn {
    cmd := "sh", args := #["-c", "read line; exit 4"], stdin := .piped }
  let waits ← (List.range 6).mapM fun _ => IO.asTask child.wait
  let early ← child.tryWait
  child.stdin.putStrLn "go"
  child.stdin.flush
  IO.println s!"pool: {early} {waits.map fun t => t.get.toOption}"
  let sleeper : IO.Process.SpawnArgs := { cmd := "sleep", args := #["10"] }
  IO.println s!"terminated: {← waitAndKill sleeper false 10}"
  IO.println s!"killed: {← waitAndKill sleeper true 10}"
  -- The child may exit before or after it is signalled, but every wait of a
  -- round gets the same code.
  let (codes, agreed) ←
    waitAndKill { cmd := "sh", args := #["-c", "exit 7"] } false 20
  IO.println s!"exiting: {codes.all fun code => code == 7 || code == 143} \
    {agreed}"
  let lock ← IO.FS.Handle.mk "childwaits.lock" .write
  lock.lock
  IO.println s!"writer: {← waitForWriter false} {← waitForWriter true}"
  lock.unlock
