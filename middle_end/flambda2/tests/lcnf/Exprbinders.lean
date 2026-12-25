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
import Lean.Expr

/-! The debugging printer on many nested binders around a term with much
sharing. For each binder, the printer searches the body for a use of the
name of the binder. If the search visited a shared subterm once for each
occurrence, the test would not finish in time. -/

open Lean

/-- A term that has `2 ^ n` leaves as a tree and `n + 3` nodes as a graph. -/
@[noinline] def shared (n : Nat) : Expr := Id.run do
  let mut e := mkApp (.const `f []) (.fvar ⟨`x⟩)
  for _ in [0:n] do
    e := mkApp e e
  return e

/-- `count` nested functions around `e`, whose binders are all named
`name`. -/
@[noinline] def wrap (count : Nat) (name : Name) (e : Expr) : Expr := Id.run do
  let mut e := e
  for _ in [0:count] do
    e := .lam name (.sort .zero) e .default
  return e

def main : IO Unit := do
  -- The sizes come from references, so that nothing is computed when the
  -- test is compiled.
  let depth ← (← IO.mkRef 23).get
  let count ← (← IO.mkRef 3000).get
  -- The body uses `x`, so the binders named `x` are renamed.
  for name in [`y, `x] do
    let s := (wrap count name (shared depth)).dbgToString
    IO.println s!"{name}: {s.length} {hash s} {s.take 60}"
