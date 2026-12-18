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

/-! A panic prints its message on Lean's standard error, which a program can
replace. A backtrace follows unless the environment variable `LEAN_BACKTRACE`
is `0`. The frames of the backtrace differ from Lean's, so the test prints
only whether a backtrace is present. -/

/-- The lines that `act` writes to standard error. -/
def captured (act : IO Unit) : IO (List String) := do
  let buffer ← IO.mkRef { : IO.FS.Stream.Buffer }
  let old ← IO.setStderr (IO.FS.Stream.ofBuffer buffer)
  try act finally discard (IO.setStderr old)
  let text := String.fromUTF8! (← buffer.get).data
  return text.splitOn "\n" |>.filter (· ≠ "")

@[noinline] def lookup (xs : Array Nat) (i : Nat) : IO Nat :=
  return xs[i]!

@[noinline] def fail (message : String) : IO Nat :=
  return panic message

@[noinline] def traced (message : String) : IO Nat :=
  return dbgTrace message fun _ => 17

def report (what : String) (act : IO Unit) : IO Unit := do
  let lines ← captured act
  let wanted := (← IO.getEnv "LEAN_BACKTRACE") != some "0"
  IO.println s!"{what}: {lines.head?}"
  IO.println s!"  backtrace as expected: \
    {(lines.drop 1).head? == (if wanted then some "backtrace:" else none)}"
  IO.println s!"  frames as expected: {(lines.length > 2) == wanted}"

def main : IO Unit := do
  report "index" do IO.println (← lookup #[1, 2, 3] 7)
  report "panic" do IO.println (← fail "a panic")
  report "trace" do IO.println (← traced "tracing")
  IO.println ((← captured (pure ())).length)
  -- On the real standard error, which run.sh compares with that of Lean. The
  -- frames of the two backtraces are compared as a single line.
  IO.println (← lookup #[1, 2, 3] 8)
