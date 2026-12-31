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

/-! A task is cancelled at about the time at which it finishes. If it has not
finished when `IO.cancel` returns, the task that depends on it is cancelled
with it. -/

@[noinline] def spin (n : Nat) (r : IO.Ref Nat) : BaseIO Unit := do
  for _ in [0:n] do
    r.modify (· + 1)

def main : IO Unit := do
  let r ← IO.mkRef 0
  let mut missed := 0
  for i in [0:100000] do
    let t ← BaseIO.asTask (pure 1)
    let dependent ← BaseIO.mapTask (fun (_ : Nat) => IO.checkCanceled) t
    -- The delay before the cancellation varies from one round to the next.
    spin ((i * 7919) % 400) r
    IO.cancel t
    let finished ← IO.hasFinished t
    let cancelled ← IO.wait dependent
    if !finished && !cancelled then
      missed := missed + 1
  IO.println s!"cancellations missed: {missed}"
