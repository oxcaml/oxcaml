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

/-! The functions of Lean's kernel on levels and expressions, which the
runtime implements: cached data, equality, orderings, loose bound
variables and printing. -/

open Lean

def nat : Expr := .const `Nat []

def x : Expr := .fvar ⟨`x⟩

def y : Expr := .fvar ⟨`y⟩

def m : Expr := .mvar ⟨`m⟩

def u : Level := .param `u

def v : Level := .max (.succ u) (.imax (.mvar ⟨`w⟩) .zero)

def f (a b : Expr) : Expr := mkApp2 (.const `f [u, v]) a b

/-- Names with macro scopes from the current module and from an imported
one. -/
def hygienic : Name := addMacroScope `M `x 1

def imported : Name := addMacroScope `M (addMacroScope `N `x.y 2) 3

/-- A binder whose body uses the binder's name as a free variable. -/
def clash (n : Name) : Expr :=
  .lam n (.sort .zero) (.app (.bvar 0) (.fvar ⟨n⟩)) .default

def exprs : List Expr :=
  [ nat, x, y, m, .bvar 0, .bvar 3, .sort .zero, .sort (.succ .zero), .sort v,
    .sort (.succ (.succ u)), .lit (.natVal 42), .lit (.strVal "a \"b\""),
    .lit (.natVal (2 ^ 70)), f x y, f (.bvar 0) (.bvar 1),
    .lam `a nat (f (.bvar 0) (.bvar 1)) .default,
    .lam `b nat (f (.bvar 0) (.bvar 1)) .implicit,
    .forallE `a nat (f (.bvar 0) x) .instImplicit,
    .forallE `a nat nat .default,
    .forallE `a nat nat .implicit,
    .forallE `a nat (.forallE `b nat (.forallE `c nat (.bvar 1) .default)
      .default) .default,
    .forallE `a nat (.forallE `b (.bvar 0) (f (.bvar 3) (.bvar 0)) .default)
      .strictImplicit,
    .letE `z nat (.lit (.natVal 1)) (f (.bvar 0) m) false,
    .letE `z nat (.lit (.natVal 1)) (f (.bvar 0) (.bvar 2)) true,
    .mdata (KVMap.empty.insert `k (.ofNat 1) |>.insert `s (.ofString "t"))
      (f x m),
    .mdata (KVMap.empty.insert `k (.ofBool true)) (f x m),
    .proj `Prod 1 (f x (.bvar 5)),
    .lam `x nat (.lam `x nat (f (.bvar 0) (f (.bvar 1) x)) .default) .default,
    .lam (.num .anonymous 3) nat (.bvar 0) .default,
    mkAppN (.const `g []) #[x, y, m, nat, .bvar 2],
    clash hygienic, clash imported, clash `x,
    .mdata (KVMap.empty.insert `k (.ofString "A\x00B")) (.bvar 0),
    .lit (.strVal "C\x00D") ]

def describe (e : Expr) : String :=
  s!"{e.dbgToString} hash={e.hash} range={e.looseBVarRange} \
     depth={e.approxDepth} flags={e.hasFVar},{e.hasExprMVar},\
     {e.hasLevelMVar},{e.hasLevelParam}"

def descriptions : List String := exprs.map describe

/-- The relation [r] over all pairs, as one string of bits per row. -/
def table (r : Expr → Expr → Bool) : List String :=
  exprs.map fun a =>
    String.ofList (exprs.map fun b => if r a b then '1' else '0')

def tables : List String :=
  table (· == ·) ++ table Expr.equal ++ table Expr.lt ++ table Expr.quickLt

def substitutions : List String :=
  let subst := #[x, f y (.bvar 0), m]
  exprs.flatMap fun e =>
    [ (e.instantiate subst).dbgToString,
      (e.instantiateRev subst).dbgToString,
      (e.instantiate1 (f m (.bvar 1))).dbgToString,
      (e.instantiateRange 1 3 subst).dbgToString,
      (e.instantiateRevRange 0 2 subst).dbgToString,
      (e.abstract #[x, m]).dbgToString,
      (e.abstractRange 1 #[y, x]).dbgToString,
      (e.liftLooseBVars 1 2).dbgToString,
      (e.lowerLooseBVars 2 1).dbgToString,
      toString ((List.range 6).map e.hasLooseBVar),
      toString ((e.abstract #[x, m, y]).instantiateRev #[x, m, y] == e),
      toString ((e.instantiate subst).hash) ]

def levels : List Level :=
  [.zero, .succ .zero, u, v, .max u v, .max v u, .imax u u, .mvar ⟨`w⟩,
   .succ (.max u v), .param `v]

def levelTable : List String :=
  levels.map fun a =>
    String.ofList (levels.map fun b => if a == b then '1' else '0') ++
      s!" {a.hash} {a.depth} {a.hasMVar} {a.hasParam}"

/-- A term with much sharing. A traversal that does not take the sharing into
account would not finish. -/
def shared (n : Nat) : Expr := Id.run do
  let mut e := f (.bvar 0) x
  for _ in [0:n] do
    e := mkApp2 (.const `h []) e e
  return e

unsafe def sameObjectImpl (a b : Expr) : BaseIO Bool :=
  pure (ptrAddrUnsafe a == ptrAddrUnsafe b)

@[implemented_by sameObjectImpl]
opaque sameObject (a b : Expr) : BaseIO Bool

def sharing : IO (List String) := do
  -- The sizes come from references, so that the two terms are built
  -- separately and share nothing.
  let size₁ ← IO.mkRef 200
  let size₂ ← IO.mkRef 200
  let e := shared (← size₁.get)
  let e' := shared (← size₂.get)
  let i := e.instantiate1 y
  return [ toString (!(← sameObject e e')),
    toString (e == e'), toString (Expr.equal e e'), toString i.hash,
    toString (i == e), toString (i.abstract #[y] == e),
    toString (e.hasLooseBVar 0), toString (e.hasLooseBVar 1),
    toString ((e.liftLooseBVars 0 1).looseBVarRange), toString (Expr.lt e e'),
    toString (Expr.quickLt e i || Expr.quickLt i e) ]

unsafe def sameImpl {α : Type} (a b : α) : Bool := ptrEq a b

/-- Whether two values are the same object. -/
@[implemented_by sameImpl]
def same {α : Type} (_ _ : α) : Bool := false

/-- An empty substitution leaves a term unchanged. The forward substitutions
return the term itself, whereas the reverse ones recreate its loose bound
variables. -/
def identities : List String :=
  exprs.map fun e =>
    s!"{same e (e.instantiate #[])} {same e (e.instantiateRange 0 0 #[])} \
      {same e (e.instantiateRev #[])} {same e (e.instantiateRevRange 0 0 #[])}"

def main : IO Unit := do
  for line in descriptions ++ tables ++ substitutions ++ levelTable do
    IO.println line
  for line in ← sharing do
    IO.println line
  for line in identities do
    IO.println line
