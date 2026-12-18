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

/-! The same check as in Isfresh.lean, but the callback only inspects a task
and nothing sleeps. -/

@[noinline] def schedule (watch : Task (Option Unit)) : BaseIO Unit := do
  let p ← IO.Promise.new (α := Unit)
  BaseIO.chainTask p.result? (sync := true) fun _ =>
    discard (IO.hasFinished watch)

@[noinline] def contend : IO Unit := do
  let a ← IO.FS.Handle.mk "first.lock" .write
  let b ← IO.FS.Handle.mk "first.lock" .write
  a.lock
  discard b.tryLock
  a.unlock

def main (args : List String) : IO Unit := do
  let watch ← IO.Promise.new (α := Unit)
  if args != ["plain"] then schedule watch.result?
  contend
  let limit := (← IO.monoMsNow) + 75
  while (← IO.monoMsNow) < limit do pure ()
  let fresh ← IO.Promise.new (α := Unit)
  if args == ["keep"] then
    IO.println (← fresh.isResolved)
    fresh.resolve ()
  else
    IO.println (← fresh.isResolved)
  watch.resolve ()
