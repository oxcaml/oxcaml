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

/-! A promise is dropped while the task that created it, which has a dedicated
domain, is sleeping. Unless the argument is `plain`, the only reference to
the promise was the value of another promise, which has been resolved and
dropped. `main` waits for the dropped promise.
-/

@[noinline] def send (ready : IO.Promise (Task (Option Nat))) (holding : Bool) :
    BaseIO Unit := do
  let p ← IO.Promise.new (α := Nat)
  if holding then
    let q ← IO.Promise.new (α := IO.Promise Nat)
    q.resolve p
  ready.resolve p.result?

def main (args : List String) : IO Unit := do
  let ready ← IO.Promise.new (α := Task (Option Nat))
  let _ ← IO.asTask (prio := .dedicated) do
    send ready (args != ["plain"])
    IO.sleep 10000
  let some result ← IO.wait ready.result? | return
  IO.println s!"got {← IO.wait result}"
  (← IO.getStdout).flush
  IO.Process.exit 0
