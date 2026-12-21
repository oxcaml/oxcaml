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

/-! Two tasks each read a line of standard input. The second is still
queued when main returns. The callback of a promise that main drops prints
"ready". -/

@[noinline] def announceOnDrop : IO Unit := do
  let p ← IO.Promise.new (α := Unit)
  IO.chainTask p.result? (sync := true) fun _ => do
    IO.println "ready"
    (← IO.getStdout).flush

@[noinline] def receive (ready : IO.Promise Unit) : IO Unit := do
  ready.resolve ()
  let line ← (← IO.getStdin).getLine
  IO.println s!"received {line.trimAscii}"
  (← IO.getStdout).flush

def main : IO Unit := do
  let ready ← IO.Promise.new (α := Unit)
  let _ ← IO.asTask (receive ready)
  discard <| IO.wait ready.result?
  let _ ← IO.asTask (receive ready)
  announceOnDrop
