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

/-! Two promises are found to be dropped at the same time. The callback on one
of them waits for the other, or polls it when the argument `poll` is given.
By then the other promise has been resolved, as in Lean, where it was dropped
first. With the argument `first`, the other promise is created second. -/

@[noinline] def abandoned : BaseIO (Task (Option Nat)) := do
  let p ← IO.Promise.new (α := Nat)
  return p.result?

@[noinline] def useBoth (a : IO.Promise Nat) (b : Task (Option Nat))
    (poll : Bool) : IO Unit := do
  IO.chainTask a.result? (sync := true) fun v => do
    IO.println s!"a: {v}"
    (← IO.getStdout).flush
    if poll then
      while !(← IO.hasFinished b) do IO.sleep 1
    IO.println s!"b: {← IO.wait b}"
    (← IO.getStdout).flush

def main (args : List String) : IO Unit := do
  if args.contains "first" then
    let a ← IO.Promise.new (α := Nat)
    let b ← abandoned
    useBoth a b (args.contains "poll")
  else
    let b ← abandoned
    let a ← IO.Promise.new (α := Nat)
    useBoth a b (args.contains "poll")
