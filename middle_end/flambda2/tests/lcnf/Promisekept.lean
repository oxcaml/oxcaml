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

/-! A promise is not dropped while the program can still resolve it, even if
the runtime looks for dropped promises before it is resolved. The runtime
does so when the main function waits for a task that no running code can
finish. -/

def dropped : BaseIO (Task (Option Nat)) := do
  let q : IO.Promise Nat ← IO.Promise.new
  return q.result?

def main : IO Unit := do
  let p : IO.Promise Nat ← IO.Promise.new
  let waiter ← IO.asTask do
    return (← IO.wait p.result!) + 1
  let dedicated ← IO.asTask (prio := .dedicated) do
    return (← IO.wait p.result!) + 2
  IO.sleep 50
  IO.println s!"dropped {← IO.wait (← dropped)}"
  IO.println s!"resolved {← p.isResolved}"
  p.resolve 5
  IO.println s!"kept {(← IO.wait waiter).toOption} \
    {(← IO.wait dedicated).toOption}"
  IO.println s!"resolved {← p.isResolved} {p.result?.get}"
