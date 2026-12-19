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

/-! A promise dropped by a task that has a thread of its own, and that waits
for it: its result is `none`. -/

def waitsForDropped : BaseIO Bool := do
  let p : IO.Promise Nat ← IO.Promise.new
  let r := p.result?
  return (← IO.wait r).isNone

def main : IO Unit := do
  let t ← IO.asTask (prio := .dedicated) waitsForDropped
  IO.println s!"dedicated: {t.get.toOption}"
  -- Several at once, with a task of the pool doing the same.
  let ts ← (List.range 4).mapM fun _ =>
    IO.asTask (prio := .dedicated) waitsForDropped
  let pooled ← IO.asTask waitsForDropped
  IO.println s!"several: {ts.map fun t => t.get.toOption} {pooled.get.toOption}"
