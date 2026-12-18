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
import Endorderdefs

/-! What a program that ends with an error, a panic or an exit does with the
standard output that it has not yet flushed. Lean flushes it before the report
of an error from `main` and before a panic that aborts. It writes it after the
message of an internal panic, and loses it when the internal panic aborts. An
error from `main` is reported once the tasks have finished. The program runs
itself again for each ending, with its standard output and standard error on
one pipe, and prints what arrives. -/

@[noinline] def fail (message : String) : IO Nat :=
  return panic message

/-- More elements than can be allocated, which is an internal panic. -/
@[noinline] def tooMany : IO Nat := do
  -- Not a constant, so that the compiler cannot compute it.
  let exponent ← (← IO.mkRef 64).get
  let a : Array Nat := Array.emptyWithCapacity (2 ^ exponent)
  return (a.push 1).size

@[noinline] def traced : IO Nat :=
  return dbgStackTrace fun _ => 17

/-- What the program does when it is run again. -/
def child (ending : String) : IO Unit := do
  IO.println "written to standard output"
  match ending with
  | "error" => throw (IO.userError "main failed")
  | "exit" =>
    IO.eprintln "written to standard error"
    IO.Process.exit 3
  | "panic" => IO.println s!"after the panic: {← fail "a panic"}"
  | "internal" => IO.println s!"not reached: {← tooMany}"
  | "trace" =>
    -- When a panic aborts, a stack trace goes to the standard error of the
    -- process, not to the stream that replaces it.
    let buffer ← IO.mkRef { : IO.FS.Stream.Buffer }
    let old ← IO.setStderr (IO.FS.Stream.ofBuffer buffer)
    let result ← traced
    discard (IO.setStderr old)
    IO.println s!"trace: {result}, captured {(← buffer.get).data.size} bytes"
  | "task" =>
    discard <| IO.asTask do
      IO.sleep 200
      IO.println "written by the task"
    throw (IO.userError "main failed")
  | _ => pure ()

/-- Runs this program again to end in the given way, with both streams on one
pipe, and returns what arrives there followed by the exit code. The settings
of the command `stdbuf`, which change how C buffers the standard streams, are
removed from its environment. -/
def ending (how : String) (env : Array (String × Option String) := #[]) :
    IO String := do
  let app ← IO.appPath
  let again :=
    if app.fileName == some "lean" then #["--run", "Endorder.lean"] else #[]
  let out ← IO.Process.output {
    cmd := "sh"
    args := #["-c", "ulimit -c 0; exec \"$0\" \"$@\" 2>&1", app.toString]
      ++ again ++ #[how]
    env := env ++ #[("LEAN_BACKTRACE", some "0"), ("_STDBUF_I", none),
      ("_STDBUF_O", none), ("_STDBUF_E", none)] }
  return s!"{out.stdout}exit code {out.exitCode}"

def main (args : List String) : IO Unit := do
  if let [how] := args then
    child how
    return
  let abort := #[("LEAN_ABORT_ON_PANIC", some "1")]
  IO.println s!"error: {repr (← ending "error")}"
  IO.println s!"exit: {repr (← ending "exit")}"
  IO.println s!"panic: {repr (← ending "panic")}"
  IO.println s!"panic that aborts: {repr (← ending "panic" abort)}"
  IO.println s!"internal panic: {repr (← ending "internal")}"
  IO.println s!"internal panic that aborts: {repr (← ending "internal" abort)}"
  -- The frames of the trace differ from Lean's.
  let trace := (← ending "trace" abort).splitOn "\n"
  IO.println s!"trace: {trace.filter (·.startsWith "trace: ")}"
  -- When Lean interprets the program, an error from `main` does not wait for
  -- the tasks, and a failing initialiser is reported by the import, in other
  -- words.
  let interpreted := (← IO.appPath).fileName == some "lean"
  let task ← ending "task"
  IO.println s!"task: {interpreted || task ==
    "written to standard output\nwritten by the task\n\
     uncaught exception: main failed\nexit code 1"}"
  let initialiser ← ending "none" #[("LEAN_TEST_END_ORDER", some "1")]
  IO.println s!"initialiser: {interpreted || initialiser ==
    "the initialiser fails\n\
     uncaught exception: the initialiser failed\nexit code 1"}"
  -- A program that Lean has compiled ends with an internal panic when an
  -- initialiser creates a promise. Otherwise the promise is created, and the
  -- failure of the initialiser ends the program before the promise is dropped.
  let promise ← ending "none" #[("LEAN_TEST_END_ORDER", some "promise")]
  let ran := (promise.splitOn "the callback must not run").length != 1
  IO.println s!"callback of the initialiser: {ran}, {
    promise.endsWith "exit code 1"}"
