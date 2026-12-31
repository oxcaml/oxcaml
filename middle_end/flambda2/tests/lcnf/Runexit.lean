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

/-! When `main` returns, a synchronous callback on a dropped promise is still
running in the thread that resolved the promise. The program ends only after
the callback has finished. -/

@[noinline] def listen (entered : IO.Ref Bool) : IO (Task (Option Nat)) := do
  let p ← IO.Promise.new (α := Nat)
  IO.chainTask p.result? (sync := true) fun v => do
    IO.println s!"begin {v}"
    (← IO.getStdout).flush
    entered.set true
    IO.sleep 200
    IO.println "done"
    (← IO.getStdout).flush
  return p.result?

def main : IO Unit := do
  let entered ← IO.mkRef false
  let _ ← IO.asTask do
    discard <| IO.wait (← listen entered)
  while !(← entered.get) do IO.sleep 1
