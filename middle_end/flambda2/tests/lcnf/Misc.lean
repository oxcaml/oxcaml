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

/-! Environment, clocks, randomness, tasks and exiting. -/

def main : IO Unit := do
  IO.println s!"HOME set {(← IO.getEnv "HOME").isSome}"
  IO.println s!"unset {← IO.getEnv "LEAN_OXCAML_SURELY_UNSET"}"
  IO.println s!"bad name {← IO.getEnv "A=B"}"
  let t0 ← IO.monoMsNow
  let n0 ← IO.monoNanosNow
  let mut acc := 0
  for i in [0:100000] do acc := acc + i
  IO.println s!"sum {acc}"
  IO.println s!"clocks {decide (t0 ≤ (← IO.monoMsNow))} {
    decide (n0 ≤ (← IO.monoNanosNow))}"
  let bytes ← IO.getRandomBytes 16
  let others ← IO.getRandomBytes 16
  -- The chance that either is all zeros, or that both are the same, is
  -- 2^-128.
  IO.println s!"random bytes {bytes.size} {bytes.toList.any (· != 0)} {
    bytes.toList != others.toList}"
  IO.println s!"no random bytes {(← IO.getRandomBytes 0).size}"
  let r ← IO.rand 10 20
  IO.println s!"rand in range {decide (10 ≤ r ∧ r ≤ 20)}"
  IO.println s!"app {(← IO.appPath).isAbsolute}"
  IO.println s!"cwd {(← IO.currentDir).isAbsolute}"
  let task ← IO.asTask (pure (6 * 7))
  match ← IO.wait task with
  | .ok v => IO.println s!"task {v}"
  | .error e => IO.println s!"task error {e}"
  let failing ← IO.asTask (throw (IO.userError "in task") : IO Nat)
  match ← IO.wait failing with
  | .ok v => IO.println s!"task {v}"
  | .error e => IO.println s!"task error {e}"
  let mapped ← IO.mapTask (fun x => pure (x + 1)) (Task.spawn fun _ => 9)
  IO.println s!"mapped {mapped.get}"
  let bound ← IO.bindTask (Task.pure 5) fun x => IO.asTask (pure (x * 2))
  IO.println s!"bound {bound.get}"
  IO.println s!"pure {(Task.pure 3).get} {((Task.pure 3).map (· + 1)).get}"
  IO.println s!"wait any {← IO.waitAny [Task.pure 1, Task.pure 2]}"
  IO.println s!"state {repr (← IO.getTaskState (Task.pure 1))}"
  IO.println s!"canceled {← IO.checkCanceled}"
  let before ← IO.monoMsNow
  let nanosBefore ← IO.monoNanosNow
  IO.sleep 20
  IO.println s!"slept {decide (before + 20 ≤ (← IO.monoMsNow))} {
    decide (nanosBefore + 20000000 ≤ (← IO.monoNanosNow))}"
  let timed ← timeit "timing (on stderr)" (pure 5)
  IO.println s!"timed {timed}"
  let cwd ← IO.Process.getCurrentDir
  IO.Process.setCurrentDir "."
  IO.println s!"same dir {cwd == (← IO.currentDir)}"
  try IO.Process.setCurrentDir "misc_no_such_dir"
  catch e => IO.println s!"chdir: {e}"
  IO.println s!"stdout tty {← (← IO.getStdout).isTty}"
  IO.print "flushed at exit"
  IO.Process.exit 0
  IO.println "not reached"
