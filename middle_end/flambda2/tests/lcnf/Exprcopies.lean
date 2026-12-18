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

/-! Traversals of a term in which many subterms are equal but are separate
objects. A traversal records the subterms that it has visited, so that a
shared subterm is visited once. If recording a subterm took time
proportional to the number of equal subterms already recorded, the test
would not finish in time. -/

open Lean

/-- `c i (c (c (c v)))`. The second argument is created at each call. -/
@[noinline] def leaf (c : Name) (v : Expr) (i : Nat) : Expr :=
  mkApp2 (.const c []) (.lit (.natVal i))
    (.app (.const c []) (.app (.const c []) (.app (.const c []) v)))

/-- A balanced tree of the leaves numbered from `lo` to `hi - 1`. -/
partial def tree (c : Name) (v : Expr) (lo hi : Nat) : Expr :=
  if hi - lo ≤ 1 then leaf c v lo
  else
    let mid := (lo + hi) / 2
    mkApp2 (.const `node []) (tree c v lo mid) (tree c v mid hi)

def describe (e : Expr) : String := s!"{e.hash} {e.looseBVarRange}"

def main : IO Unit := do
  -- The sizes come from references, so that the trees are built when the
  -- test runs and share nothing.
  let size ← (← IO.mkRef 200000).get
  let size' ← (← IO.mkRef 200000).get
  let x : Expr := .fvar ⟨`x⟩
  let t := tree `c (.bvar 0) 0 size
  IO.println s!"instantiate1 {describe (t.instantiate1 x)}"
  IO.println s!"instantiateRev {describe (t.instantiateRev #[x])}"
  IO.println s!"liftLooseBVars {describe (t.liftLooseBVars 0 1)}"
  let t₁ := tree `c (.bvar 1) 0 size
  IO.println s!"lowerLooseBVars {describe (t₁.lowerLooseBVars 1 1)}"
  IO.println s!"hasLooseBVar {t₁.hasLooseBVar 0}"
  IO.println s!"abstract {describe ((tree `c x 0 size).abstract #[x])}"
  let t' := tree `c (.bvar 0) 0 size'
  IO.println s!"== {t == t'}"
  IO.println s!"equal {Expr.equal t t'}"
  IO.println s!"lt {Expr.lt t t'}"
  IO.println s!"quickLt {Expr.quickLt t t'}"
