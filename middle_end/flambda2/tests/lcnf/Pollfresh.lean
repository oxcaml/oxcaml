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

/-! The same check as in Isfresh.lean, but the program allocates enough for
collections to happen without sleeps, locks or blocking calls. -/

@[noinline] def schedule (watch : Task (Option Unit)) : BaseIO Unit := do
  let p ← IO.Promise.new (α := Unit)
  BaseIO.chainTask p.result? (sync := true) fun _ =>
    discard (IO.hasFinished watch)

def main (args : List String) : IO Unit := do
  let watch ← IO.Promise.new (α := Unit)
  schedule watch.result?
  for _ in [:(args.headD "4096").toNat!] do
    let p ← IO.Promise.new (α := Unit)
    p.resolve ()
  let fresh ← IO.Promise.new (α := Unit)
  IO.println (← fresh.isResolved)
  watch.resolve ()
