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

/-! Constructor indices of values that a lambda captures, where the function
that Lean's compiler creates for the lambda receives them without their
types. -/

inductive Paint where
  | red | green | blue
  deriving DecidableEq

inductive Shape where
  | dot
  | circle (r : Nat)
  | square
  | rect (w h : Nat)
  deriving DecidableEq

def shapeOf (n : Nat) : Shape :=
  match n % 4 with
  | 0 => .dot
  | 1 => .circle n
  | 2 => .square
  | _ => .rect n (n + 1)

def paintOf (n : Nat) : Paint :=
  match n % 3 with
  | 0 => .red
  | 1 => .green
  | _ => .blue

inductive Tree where
  | leaf : Nat → Tree
  | ask : (Bool → Tree) → Tree

def Tree.run : Tree → Bool → Nat
  | .leaf n, _ => n
  | .ask k, b => (k b).run b

def classify (x : Nat × Paint) : Tree :=
  match x.1 with
  | 0 => .leaf 0
  | n + 1 =>
    .ask fun b => if b && decide (x.2 = .green) then .leaf n else .leaf 1

def shapeTree (x : Nat × Shape) : Tree :=
  match x.1 with
  | 0 => .leaf 0
  | n + 1 => .ask fun b => if b then .leaf (x.2.ctorIdx + n) else .leaf 100

/-! The same lambda in another declaration. Lean creates one function for
the two. -/

def shapeTree' (x : Shape × Nat) (y : Nat × Paint) : Tree :=
  match y.1, x.2 with
  | 0, _ => .leaf 7
  | _, 0 => .leaf 8
  | _, n + 1 => .ask fun b => if b then .leaf (x.1.ctorIdx + n) else .leaf 100

/-! The type of the captured value is a parameter of the declaration. -/

def generic {α : Type} [DecidableEq α] (x : Nat × α) (y : α) : Tree :=
  match x.1 with
  | 0 => .leaf 0
  | n + 1 => .ask fun b => if b && decide (x.2 = y) then .leaf n else .leaf 1

/-! Two captured components. -/

def both (x : Paint × Shape) : Tree :=
  if x.1 = .red ∨ x.2 = .dot then .leaf 77
  else
    .ask fun b =>
      if b then .leaf (x.1.ctorIdx * 10 + x.2.ctorIdx) else .leaf 5

/-! A lambda inside a lambda. -/

def nested (x : Nat × Shape) : Tree :=
  match x.1 with
  | 0 => .leaf 0
  | n + 1 =>
    .ask fun b => .ask fun c =>
      if b && c then .leaf (x.2.ctorIdx + n) else .leaf 50

/-! A local recursive function. -/

def countdown (x : Nat × Shape) : Nat :=
  match x.1 with
  | 0 => 0
  | n + 1 =>
    let rec go : Nat → Nat → Nat
      | 0, acc => acc + x.2.ctorIdx
      | k + 1, acc => go k (acc * 4 + x.2.ctorIdx)
    go n 0

/-! A lambda passed to a function of the library, which Lean specialises. -/

def mapped (x : Nat × Shape) (xs : List Nat) : List Nat :=
  match x.1 with
  | 0 => []
  | n + 1 => xs.map fun i => i * 10 + x.2.ctorIdx + n

def folded (x : Nat × Shape) (xs : Array Nat) : Nat :=
  match x.1 with
  | 0 => 0
  | n + 1 => xs.foldl (fun acc i => acc * 4 + x.2.ctorIdx + i + n) 0

/-! A captured field of a field. -/

def deep (x : Nat × (Nat × Shape)) : Tree :=
  match x.1, x.2.1 with
  | 0, _ => .leaf 0
  | _, 0 => .leaf 1
  | n + 1, m + 1 =>
    .ask fun b => if b then .leaf (x.2.2.ctorIdx + n + m) else .leaf 2

/-! A captured result of a call that has lost its type. -/

def fromList (xs : List Shape) (n : Nat) : Tree :=
  let shape := xs.getD n .dot
  match n with
  | 0 => .leaf shape.ctorIdx
  | k + 1 => .ask fun b => if b then .leaf (shape.ctorIdx + k) else .leaf 9

def main (args : List String) : IO Unit := do
  let n := 8 + args.length
  let range := List.range n
  let run (t : Tree) := (t.run true, t.run false)
  IO.println s!"classify: {range.map fun i => run (classify (i, paintOf i))}"
  IO.println s!"shape: {range.map fun i => run (shapeTree (i, shapeOf i))}"
  IO.println s!"shape': {range.map fun i =>
    run (shapeTree' (shapeOf i, i) (i / 2, paintOf i))}"
  IO.println s!"generic: {range.map fun i =>
    (run (generic (i, shapeOf i) .square), run (generic (i, paintOf i) .blue))}"
  IO.println s!"both: {range.map fun i => run (both (paintOf i, shapeOf i))}"
  IO.println s!"nested: {range.map fun i => run (nested (i, shapeOf i))}"
  IO.println s!"countdown: {range.map fun i => countdown (i, shapeOf i)}"
  IO.println s!"mapped: {range.map fun i => mapped (i, shapeOf i) [1, 2]}"
  IO.println s!"folded: {range.map fun i => folded (i, shapeOf i) #[1, 2]}"
  IO.println s!"deep: {range.map fun i => run (deep (i, i / 2, shapeOf i))}"
  let shapes := range.map shapeOf
  IO.println s!"list: {range.map fun i => run (fromList shapes i)}"
