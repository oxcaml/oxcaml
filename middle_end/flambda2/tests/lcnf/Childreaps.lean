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

/-! Checks that a child process that has exited does not remain a zombie when
nothing waits for it, and that its exit status is still available to a later
wait. -/

/-- The state of a process as reported by `ps`: empty once the process has
been reaped, and starting with `Z` while it is a zombie. -/
def state (pid : UInt32) : IO String := do
  let out ← IO.Process.output {
    cmd := "ps", args := #["-o", "stat=", "-p", toString pid] }
  return out.stdout.trimAscii.toString

/-- Whether the process disappears within a short time. -/
partial def collected (pid : UInt32) (tries : Nat := 100) : IO Bool := do
  if (← state pid) == "" then return true
  if tries == 0 then return false
  IO.sleep 50
  collected pid (tries - 1)

def exits (code : Nat) : IO.Process.SpawnArgs :=
  { cmd := "sh", args := #["-c", s!"exit {code}"] }

def main : IO Unit := do
  let child ← IO.Process.spawn (exits 3)
  IO.println s!"collected: {← collected child.pid}"
  IO.println s!"later: {← child.tryWait} {← child.wait} {← child.tryWait}"
  -- A child that nothing refers to any more.
  let pid ← (·.pid) <$> IO.Process.spawn (exits 4)
  IO.println s!"dropped: {← collected pid}"
  -- Children spawned by several threads, some of which wait for their child.
  let tasks ← (List.range 8).mapM fun i =>
    IO.asTask (prio := .dedicated) do
      let child ← IO.Process.spawn (exits (10 + i))
      let code ← if i % 2 == 0 then some <$> child.wait else pure none
      return (child.pid, code, (child.wait : IO UInt32))
  let children ← tasks.mapM fun task => IO.ofExcept task.get
  let gone ← children.mapM fun (pid, _, _) => collected pid
  IO.println s!"threads: {gone} {children.map (·.2.1)}"
  let codes ← children.mapM fun (_, _, wait) => wait
  IO.println s!"codes: {codes}"
  -- A child that is still running is left alone.
  let child ← IO.Process.spawn {
    cmd := "sh", args := #["-c", "read line; exit 5"], stdin := .piped }
  discard <| IO.Process.spawn (exits 6)
  IO.println s!"running: {← child.tryWait} {(← state child.pid) != ""}"
  let (stdin, child) ← child.takeStdin
  stdin.putStrLn "go"
  stdin.flush
  IO.println s!"finished: {← child.wait} {← collected child.pid}"
