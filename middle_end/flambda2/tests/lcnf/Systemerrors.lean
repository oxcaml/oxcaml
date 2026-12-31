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

/-! Errors of the system that the runtime must translate as Lean does: a code
that OxCaml's `Unix` library does not name, an error that a read from a
handle reports, a failure to open the source of random bytes, a failure to
create the pipes of a child, and a count of random bytes that cannot be
allocated. -/

def executable : IO.FileRight :=
  { user := { read := true, write := true, execution := true } }

def attempt {α : Type} (what : String) (act : IO α) : IO Unit := do
  match ← act.toBaseIO with
  | .ok _ => IO.println s!"{what}: no error"
  | .error e => IO.println s!"{what}: {repr (toString e)}"

/-- A file that is open for writing cannot be executed. -/
def busy : IO Unit := do
  IO.FS.writeFile "busy.sh" "#!/bin/sh\necho not busy\n"
  IO.setAccessRights "busy.sh" executable
  let h ← IO.FS.Handle.mk "busy.sh" .append
  attempt "text file busy" (IO.Process.output { cmd := "./busy.sh" })
  h.flush
  IO.FS.removeFile "busy.sh"

/-- A read of the status of a process that no longer exists fails. Without
/proc, the file cannot be opened. -/
def gone : IO Unit := do
  let child ← IO.Process.spawn { cmd := "cat", stdin := .piped }
  match ← (IO.FS.Handle.mk s!"/proc/{child.pid}/stat" .read).toBaseIO with
  | .error _ =>
    child.kill
    discard child.wait
    IO.println "read: no /proc"
  | .ok h =>
    child.kill
    discard child.wait
    attempt "read" (h.read 100)
    attempt "getLine" h.getLine

/-- Opens handles until no descriptor is left, and returns them. -/
partial def exhaust (handles : Array IO.FS.Handle) :
    IO (Array IO.FS.Handle) := do
  match ← (IO.FS.Handle.mk "/dev/null" .read).toBaseIO with
  | .ok h => exhaust (handles.push h)
  | .error _ => return handles

def main (args : List String) : IO Unit := do
  if args == ["random"] then
    -- With no descriptor left, the device cannot be opened.
    let handles ← exhaust #[]
    attempt "random bytes without descriptors" (IO.getRandomBytes 4)
    -- The pipes of a child are created before anything else. Their error
    -- names neither the command nor the working directory. Standard output
    -- is only flushed, for a child that inherits standard input, once the
    -- pipes exist, so the output above follows the line on standard error.
    attempt "child without descriptors" (IO.Process.output { cmd := "true" })
    attempt "child in a missing directory without descriptors"
      (IO.Process.output { cmd := "true", cwd := some "missing-dir" })
    match ← (IO.Process.spawn { cmd := "true", stdout := .piped }).toBaseIO with
    | .ok _ => IO.eprintln "piped child without descriptors: no error"
    | .error e => IO.eprintln s!"piped child without descriptors: {e}"
    IO.println s!"handles kept: {decide (handles.size > 0)}"
    return
  busy
  gone
  -- Not a constant, so that the compiler cannot compute it.
  let exponent ← (← IO.mkRef 64).get
  attempt "too many random bytes"
    (IO.getRandomBytes (USize.ofNat (2 ^ exponent - 1)))
  -- The program runs itself again under a low limit on the number of
  -- descriptors.
  let app ← IO.appPath
  let again :=
    if app.fileName == some "lean" then #["--run", "Systemerrors.lean"]
    else #[]
  let out ← IO.Process.output {
    cmd := "sh"
    args := #["-c", "ulimit -n 64; exec \"$0\" \"$@\" 2>&1", app.toString]
      ++ again ++ #["random"] }
  IO.print out.stdout
  IO.println s!"exit code {out.exitCode} {repr out.stderr}"
