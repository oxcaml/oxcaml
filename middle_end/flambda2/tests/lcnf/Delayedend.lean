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

/-! A synchronous callback on a promise that is dropped at the end of the
program, after worker tasks have run. The callback runs while the pool is
otherwise idle, and the program ends only after the callback has finished.
`main` uses the promise for the last time after its final output, so that
the lines are printed in a fixed order in Lean too. -/

@[noinline] def pause (v : Option Nat) : IO Unit := do
  IO.println s!"got {v}"
  (← IO.getStdout).flush
  IO.sleep 60
  IO.println "done"

def main : IO Unit := do
  let jobs ← (List.range 8).mapM fun _ => BaseIO.asTask (IO.sleep 10)
  for j in jobs do IO.wait j
  let p ← IO.Promise.new (α := Nat)
  IO.chainTask p.result? (sync := true) pause
  IO.println s!"resolved: {← p.isResolved}"
  if ← p.isResolved then IO.println "resolved since"
