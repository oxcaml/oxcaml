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

/-! A promise whose only reference is the value of another promise, which has
been resolved and dropped. At the end of the program the promise is found to
be dropped, and the task waiting for it continues. When no argument is
given, the promise is dropped without being stored in another one. `main`
uses the promise for the last time after its final output, so that the lines
are printed in a fixed order in Lean too. -/

@[noinline] def report (t : Task (Option Nat)) (ready : IO.Promise Unit) :
    IO Unit := do
  ready.resolve ()
  IO.println s!"got {← IO.wait t}"
  (← IO.getStdout).flush

def main (args : List String) : IO Unit := do
  let ready ← IO.Promise.new (α := Unit)
  let p ← IO.Promise.new (α := Nat)
  let _ ← IO.asTask (report p.result? ready)
  discard <| IO.wait ready.result?
  IO.sleep 50
  if !args.isEmpty then
    let q ← IO.Promise.new (α := IO.Promise Nat)
    q.resolve p
    discard <| IO.wait q.result?
  IO.println s!"resolved: {← p.isResolved}"
  if ← p.isResolved then IO.println "resolved since"
