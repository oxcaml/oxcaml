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

/-! Repeated substitution of a term that has a loose bound variable for a
bound variable that occurs twice under a binder. The substituted term is
lifted under the binder. If it were lifted once for each occurrence, the size
of the term would double at each step, and the test would not finish. -/

open Lean

def binder (body : Expr) : Expr := .lam `y (.sort .zero) body .default

/-- `fun y => g #1 #1` with `e` substituted for `#1`, without the binder. The
two occurrences of `#1` are one object. -/
@[noinline] def step (e : Expr) : Expr :=
  let b := mkBVar 1
  ((binder (mkApp2 (.const `g []) b b)).instantiate1 e).bindingBody!

/-- The same substitution, done by `headBeta` on a redex. -/
@[noinline] def stepBeta (e : Expr) : Expr :=
  let b := mkBVar 1
  let f := Expr.lam `x (.sort .zero) (binder (mkApp2 (.const `g []) b b))
    .default
  (Expr.app f e).headBeta.bindingBody!

/-- The same substitution for the bound variables that `abstract` creates
for the two occurrences of one free variable. -/
@[noinline] def stepAbstract (x e : Expr) : Expr :=
  (((binder (mkApp2 (.const `g []) x x)).abstract #[x]).instantiate1 e)
    |>.bindingBody!

/-- The same substitution among several, in either order. The other bound
variable is replaced by a constant. -/
@[noinline] def stepSeveral (rev : Bool) (e : Expr) : Expr :=
  let b := mkBVar 1
  let c := mkBVar 2
  let body := binder (mkApp4 (.const `g []) b c b c)
  let k : Expr := .const `k []
  let r := if rev then body.instantiateRev #[k, e] else body.instantiate #[e, k]
  r.bindingBody!

def iterate (count : Nat) (f : Expr → Expr) : String := Id.run do
  let mut e : Expr := mkApp (.const `f []) (.bvar 0)
  for _ in [0:count] do
    e := f e
  return s!"{e.hash} {e.looseBVarRange} {e.approxDepth}"

def main : IO Unit := do
  -- The count comes from a reference, so that nothing is computed when the
  -- test is compiled.
  let count ← (← IO.mkRef 300).get
  IO.println s!"instantiate1 {iterate count step}"
  IO.println s!"headBeta {iterate count stepBeta}"
  IO.println s!"abstract {iterate count (stepAbstract (.fvar ⟨`x⟩))}"
  IO.println s!"instantiate {iterate count (stepSeveral false)}"
  IO.println s!"instantiateRev {iterate count (stepSeveral true)}"
  IO.println s!"few steps {(List.range 6).map fun n => iterate n step}"
