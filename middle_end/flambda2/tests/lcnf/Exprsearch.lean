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
import Lean.Util.FindExpr
import Lean.Util.ReplaceExpr
import Lean.Util.InstantiateLevelParams

/-! The traversals of expressions that take a function, and the
instantiation of level parameters: `Expr.replace`, `Expr.find?`,
`Expr.findExt?` and `Expr.instantiateLevelParams`. -/

open Lean

def nat : Expr := .const `Nat []

def x : Expr := .fvar ⟨`x⟩

def m : Expr := .mvar ⟨`m⟩

def u : Level := .param `u

def v : Level := .param `v

def w : Level := .mvar ⟨`w⟩

def f (a b : Expr) : Expr := mkApp2 (.const `f [u, .max u v]) a b

def one : Expr := .lit (.natVal 1)

def exprs : List Expr :=
  [ nat, x, m, .bvar 0, .sort u, one, f x (.bvar 1), f (f one x) (f m one),
    .lam `a nat (f (.bvar 0) one) .default,
    .forallE `a (.sort (.succ u))
      (.lam `b nat (f (.bvar 1) (.bvar 0)) .implicit) .default,
    .letE `z (.sort v) (f one one) (f (.bvar 0) (.bvar 1)) false,
    .mdata (KVMap.empty.insert `k (.ofNat 1)) (f x (.sort (.imax u v))),
    .proj `Prod 1 (f (.bvar 2) m),
    mkAppN (.const `g [v]) #[x, one, nat, .bvar 0, .app nat one],
    .app (.lam `a nat (.app (.bvar 0) one) .default) (.app (.app nat one) one) ]

def describe (e : Expr) : String :=
  s!"{e.dbgToString} hash={e.hash} range={e.looseBVarRange} \
     depth={e.approxDepth} flags={e.hasFVar},{e.hasExprMVar},\
     {e.hasLevelMVar},{e.hasLevelParam}"

def describe? : Option Expr → String
  | none => "none"
  | some e => describe e

unsafe def sameImpl {α : Type} (a b : α) : Bool := ptrEq a b

/-- Whether two values are the same object. -/
@[implemented_by sameImpl]
def same {α : Type} (_ _ : α) : Bool := false

def replacements : List (Expr → Option Expr) :=
  [ fun e => if e.isBVar then some one else none,
    fun e => if e.isConstOf `f then some x else none,
    fun e => if e.isLambda then some e.bindingBody! else none,
    fun e => if e.isApp && e.appArg!.isLit then some (.app e.appArg! e.appFn!)
      else none,
    fun e => if e.isLit then some (f e e) else none,
    fun e => if e.approxDepth == 1 then some (.sort .zero) else none,
    fun e => some (.app e e) ]

def replaced : List String :=
  exprs.flatMap fun e =>
    replacements.map (fun r =>
      let e' := e.replace r
      s!"{describe e'} {Expr.equal e' (e.replaceNoCache r)}")
    ++ [ s!"{same e (e.replace fun _ => none)} \
          {same e (e.replace fun e => if e.isFVar then some e else none)}" ]

def predicates : List (Expr → Bool) :=
  [ Expr.isBVar, Expr.isLit, Expr.isMVar, Expr.isLambda, Expr.isSort,
    fun e => e.isApp && e.appArg!.isLit,
    -- The function of an application with two arguments is a partial
    -- application.
    fun e => e.isApp && e.appFn!.isConst,
    fun e => e.isApp && e.appFn!.isApp,
    fun e => e.approxDepth == 1 && !e.hasLooseBVars,
    fun _ => false, fun _ => true ]

def steps : List (Expr → Expr.FindStep) :=
  [ fun e => if e.isApp && e.appFn!.isConst then .found else .visit,
    fun e => if e.isApp && e.appFn!.isApp then .found else .visit,
    fun e => if e.isLambda then .done else if e.isBVar then .found else .visit,
    fun e => if e.isLit then .found
      else if e.isApp && e.getAppNumArgs ≥ 2 then .done else .visit,
    fun e => if e.isLit then .found else if e.isApp then .visit else .done,
    fun _ => .done, fun _ => .found, fun _ => .visit ]

def found : List String :=
  exprs.flatMap fun e =>
    predicates.map (fun p => describe? (e.find? p))
    ++ steps.map (fun s => describe? (e.findExt? s))
    ++ [ toString (exprs.map fun e' => e'.occurs e) ]

def levels : List Level :=
  [ .zero, .succ .zero, u, v, w, .succ u, .succ (.succ v), .max u v, .max u u,
    .max v u, .max (.succ u) u, .max u (.succ (.succ u)), .max (.max u v) v,
    .max u (.max v u), .max w u, .max u .zero, .max (.succ .zero) u,
    .max (.succ u) (.succ (.succ .zero)), .imax u v, .imax u u, .imax v u,
    .imax u (.succ v), .imax u .zero, .imax .zero u, .imax w u,
    .imax (.succ u) (.max v w), .imax u (.imax v u), .succ (.max u v),
    .succ (.imax (.max u v) (.succ u)), .max (.imax u v) (.imax v u),
    .param `x ]

def substitutions : List (List Name × List Level) :=
  [ ([`u], [.zero]), ([`u], [.succ .zero]), ([`u], [v]), ([`v], [u]),
    ([`u, `v], [v, u]), ([`u, `v], [.zero, .zero]),
    ([`u, `v], [.succ w, .succ .zero]), ([`v, `u], [.max u v, .imax v w]),
    -- The first of two entries for one name is used.
    ([`u, `u], [.zero, .succ .zero]),
    -- The extra elements of the longer list are ignored.
    ([`x, `u, `v], [w, .succ (.succ .zero)]), ([`v], [.zero, w]),
    ([`y], [.zero]), ([], [.zero]), ([`u], []) ]

def describeLevel (l : Level) : String :=
  s!"{l} hash={l.hash} depth={l.depth} flags={l.hasMVar},{l.hasParam}"

def instantiatedLevels : List String :=
  levels.flatMap fun l =>
    substitutions.map fun (names, values) =>
      let sort := (Expr.sort l).instantiateLevelParams names values
      let const := (Expr.const `c [l, .succ l, w]).instantiateLevelParams names
        values
      -- Without parameters, and with an empty list, the term itself is
      -- returned.
      s!"{describeLevel sort.sortLevel!} \
        {const.constLevels!.map describeLevel} \
        {sort.sortLevel! == l.instantiateParams names values} \
        {sort.hash == (Expr.sort (l.instantiateParams names values)).hash} \
        {same sort (Expr.sort l)} {const.hash}"

def instantiated : List String :=
  exprs.flatMap fun e =>
    substitutions.map fun (names, values) =>
      let e' := e.instantiateLevelParams names values
      s!"{describe e'} \
        {Expr.equal e' (e.instantiateLevelParamsNoCache names values)} \
        {Expr.equal e' (e.instantiateLevelParamsArray names.toArray
          values.toArray)} {same e e'}"

/-- A term with much sharing, which also occurs under different numbers of
binders. A traversal that does not take the sharing into account would not
finish. -/
def shared (n : Nat) : Expr := Id.run do
  let mut e := f (.sort u) x
  for _ in [0:n] do
    e := mkApp2 (.const `h [u]) e (.lam `a nat (mkApp2 (.bvar 0) e e) .default)
  return e

def sharing : IO (List String) := do
  let e := shared (← (← IO.mkRef 200).get)
  let replaced := e.replace fun e => if e.isFVar then some one else none
  let instantiated := e.instantiateLevelParams [`u] [.succ .zero]
  return [ toString replaced.hash, toString (replaced.find? Expr.isFVar).isSome,
    describe? (e.find? Expr.isFVar), describe? (e.find? Expr.isMVar),
    describe? (e.findExt? fun e => if e.isMVar then .found else .visit),
    toString instantiated.hash, toString instantiated.hasLevelParam,
    toString (same e (e.instantiateLevelParams [`v] [.zero])) ]

def main : IO Unit := do
  for line in replaced ++ found ++ instantiatedLevels ++ instantiated do
    IO.println line
  for line in ← sharing do
    IO.println line
