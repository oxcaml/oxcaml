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

/-! A reference is modified by a function that sleeps, while a promise whose
callback modifies the same reference has been dropped. The callback must not
run in the middle of the modification, because it would then wait for the
reference indefinitely. The time at which the callback runs depends on when
the promise is found to be dropped, and is not visible in the output. -/

@[noinline] def schedule (r : IO.Ref Nat) : BaseIO Unit := do
  let p ← IO.Promise.new (α := Unit)
  BaseIO.chainTask p.result? (sync := true) fun _ => r.modify (· + 1)

def main (args : List String) : IO Unit := do
  let r ← IO.mkRef 0
  schedule r
  if args.isEmpty then
    r.modify fun n => dbgSleep 1 fun _ => n + 1
  else
    IO.sleep 1
    r.modify (· + 1)
  IO.println s!"modified: {decide ((← r.get) ≥ 1)}"
