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

/-! Constructor indices of types with computed fields. Lean builds the values
of such a type with the constructors of another type, which hold the computed
fields, and a constructor may be an object in one type and not in the other.
The index is computed by a match at the type whose constructors built the
value (see `ctorIndex` in lean/tools/LcnfExport/ToSexp.lean). The other types
here have constructors whose fields do not all exist at run time. -/

/-- `waiting` has no field that exists at run time, so it is not an object in
`Step`. It holds the computed field in `Step._impl`, where it is an object. -/
inductive Step where
  | waiting (token : ST.Internal.Void Unit)
  | ready (n : Nat)
  | done
with
  @[computed_field] cost : Step → Nat
    | .waiting _ => 1
    | .ready n => n
    | .done => 0

@[noinline] def Step.index (x : Step) : Nat := x.ctorIdx

@[noinline] def Step.name : Step → String
  | .waiting _ => "waiting"
  | .ready n => s!"ready {n}"
  | .done => "done"

@[noinline] def Step.get : Step → Nat
  | .ready n => n
  | _ => 100

def steps : List Step := [.waiting (ST.Internal.Void.mk ()), .ready 5, .done]

/-- The same constructors without a computed field. -/
inductive Plain where
  | waiting (token : ST.Internal.Void Unit)
  | ready (n : Nat)
  | done

@[noinline] def Plain.index (x : Plain) : Nat := x.ctorIdx

@[noinline] def Plain.name : Plain → String
  | .waiting _ => "waiting"
  | .ready n => s!"ready {n}"
  | .done => "done"

def plains : List Plain := [.waiting (ST.Internal.Void.mk ()), .ready 5, .done]

/-- Constructors whose only fields are proofs. -/
inductive Proved where
  | none (h : True)
  | some (n : Nat) (h : n > 0)
  | other
with
  @[computed_field] size : Proved → Nat
    | .none _ => 0
    | .some n _ => n
    | .other => 7

@[noinline] def Proved.index (x : Proved) : Nat := x.ctorIdx

@[noinline] def Proved.name : Proved → String
  | .none _ => "none"
  | .some n _ => s!"some {n}"
  | .other => "other"

def proveds : List Proved := [.none trivial, .some 3 (by decide), .other]

/-- Constructors whose only fields have one value. -/
inductive Units where
  | u (x : Unit)
  | p (x : PUnit)
  | n (k : Nat)
  | e
with
  @[computed_field] size : Units → Nat
    | .u _ => 1
    | .p _ => 2
    | .n k => k
    | .e => 4

@[noinline] def Units.index (x : Units) : Nat := x.ctorIdx

@[noinline] def Units.name : Units → String
  | .u _ => "u"
  | .p _ => "p"
  | .n k => s!"n {k}"
  | .e => "e"

def units : List Units := [.u (), .p ⟨⟩, .n 9, .e]

/-- A recursive type with a computed field. -/
inductive Tree where
  | leaf
  | tip (n : Nat)
  | node (l r : Tree)
  | stop (token : ST.Internal.Void Unit)
with
  @[computed_field] size : Tree → Nat
    | .leaf => 1
    | .tip _ => 1
    | .node l r => l.size + r.size
    | .stop _ => 0

@[noinline] def Tree.index (x : Tree) : Nat := x.ctorIdx

@[noinline] def Tree.sameCtor (x y : Tree) : Bool := x.ctorIdx == y.ctorIdx

def trees : List Tree :=
  [.leaf, .tip 3, .node .leaf (.tip 1), .stop (ST.Internal.Void.mk ()),
   .node (.stop (ST.Internal.Void.mk ())) .leaf]

def main : IO Unit := do
  IO.println (steps.map fun s => (s.index, s.name, s.get, s.cost))
  IO.println (plains.map fun s => (s.index, s.name))
  IO.println (proveds.map fun s => (s.index, s.name, s.size))
  IO.println (units.map fun s => (s.index, s.name, s.size))
  IO.println (trees.map fun s => (s.index, s.size))
  IO.println (trees.map fun s => trees.map fun t => s.sameCtor t)
