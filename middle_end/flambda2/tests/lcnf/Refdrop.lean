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

/-! A reference contains the last use of a promise. While the reference is
being modified, the promise is not reachable from it, so the function that
modifies it can wait for the promise, which is then dropped unresolved. -/

@[noinline] def make : BaseIO (IO.Ref (Option (IO.Promise Nat))) := do
  let p ← IO.Promise.new
  IO.mkRef (some p)

@[noinline] def drain (old : Option (IO.Promise Nat)) :
    Option Nat × Option (IO.Promise Nat) :=
  match old with
  | none => (some 0, none)
  | some p => (p.result?.get, none)

def main : IO Unit := do
  let r ← make
  let x ← r.modifyGet drain
  IO.println s!"result: {x}"
  IO.println s!"empty: {(← r.get).isNone}"
