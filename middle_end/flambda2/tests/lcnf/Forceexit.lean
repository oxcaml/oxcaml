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

/-! `forceExit` leaves the program immediately, without running the rest of
it. The program exits with the code passed to `forceExit`, and output
flushed before the call is preserved. -/

def cleanup : IO Unit := IO.println "not reached"

def main : IO UInt32 := do
  let out ← IO.getStdout
  out.putStrLn "before the exit"
  out.flush
  let err ← IO.getStderr
  err.putStrLn "on standard error"
  err.flush
  try
    let n : Nat ← IO.Process.forceExit 37
    IO.println s!"not reached: {n}"
  finally
    cleanup
  return 1
