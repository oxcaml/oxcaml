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

/-! A reference is taken by the main thread, which leaves the matching `put`
to a task and returns. Another task that modifies the reference waits for
that `put`, also while the program ends: it adds one to the value that was
put, and never to the value that the reference had when it was taken. -/

unsafe def main : IO Unit := do
  let r ← IO.mkRef (0 : Nat)
  let gate : IO.Promise Unit ← IO.Promise.new
  let started : IO.Promise Unit ← IO.Promise.new
  let _ ← IO.asTask (prio := .dedicated) do
    let _ ← IO.wait gate.result?
    started.resolve ()
    r.modify (· + 1)
    IO.println s!"modified: {← r.get}"
  let _ ← IO.asTask (prio := .dedicated) do
    let _ ← IO.wait started.result?
    IO.sleep 250
    IO.println "putting 100"
    r.put 100
  let _ ← r.take
  gate.resolve ()
