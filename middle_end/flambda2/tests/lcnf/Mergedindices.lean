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

/-! Constructor indices of two types that Lean's compiler computes with one
call, because the mono code of the two computations is the same. No single
type is right for such a call. The exporter exports these declarations from a
rerun of Lean's mono passes that keeps the two computations apart (see
lean/tools/LcnfExport/Rerun.lean). A program here prints a wrong index if
the rerun merges the two as well. -/

inductive P where
  | a
  | b (n : Nat)
  | c

inductive Q where
  | a (n : Nat)
  | b
  | c

def ps : Array P := #[.a, .b 1, .c]

def qs : Array Q := #[.a 1, .b, .c]

@[noinline] def run (f : Nat → Nat) : Nat := f 1 + f 2

/-- The two lambdas capture a value whose type the mono code has lost, so
they have the same mono code, and Lean lifts them to one function. -/
@[noinline] def liftP (c : Nat × P) : Nat :=
  let v := c.2
  run (fun j => v.ctorIdx + j)

@[noinline] def liftQ (c : Nat × Q) : Nat :=
  let v := c.2
  run (fun j => v.ctorIdx + j)

/-- The same two lambdas in one declaration. -/
@[noinline] def liftBoth (c : Nat × P) (d : Nat × Q) : Nat :=
  let v := c.2
  let w := d.2
  run (fun j => v.ctorIdx + j) + 100 * run (fun j => w.ctorIdx + j)

/-- The same, where each lambda is in a function that Lean compiles to a
function without its unused parameters. -/
def liftedP (x : Nat × P) : Nat :=
  match x.1 with
  | 0 => 0
  | n + 1 => run fun k => x.2.ctorIdx + n + k

def liftedQ (x : Nat × Q) : Nat :=
  match x.1 with
  | 0 => 0
  | n + 1 => run fun k => x.2.ctorIdx + n + k

inductive Tag where
  | p
  | q

def Tag.type : Tag → Type
  | .p => P
  | .q => Q

structure Dyn where
  tag : Tag
  val : tag.type

/-- The type of the field depends on another field. The two alternatives
have the same mono code, so Lean replaces the match on the first field by one
of them. -/
@[noinline] def dynIndex (d : Dyn) : Nat :=
  match d with
  | ⟨.p, v⟩ => P.ctorIdx v
  | ⟨.q, v⟩ => Q.ctorIdx v

/- A declaration with such a match, in a mutual block with a declaration
that has no index. The first is exported from the rerun and the second from
the stored code. -/
mutual
def evenIndex (d : Dyn) (n : Nat) : Nat :=
  match n with
  | 0 =>
    match d with
    | ⟨.p, v⟩ => P.ctorIdx v
    | ⟨.q, v⟩ => Q.ctorIdx v
  | n + 1 => oddIndex d n
def oddIndex (d : Dyn) (n : Nat) : Nat :=
  match n with
  | 0 => 7
  | n + 1 => evenIndex d n
end

/-- Such a match whose result is used afterwards. Lean's code has the code
that follows in the place of each alternative, and the rerun keeps a join
point. -/
@[noinline] def plusIndex (d : Dyn) (k : Nat) : Nat :=
  (match d with
   | ⟨.p, v⟩ => P.ctorIdx v
   | ⟨.q, v⟩ => Q.ctorIdx v) * 10 + k

structure Header where
  tag : Tag
  size : Nat

structure Deep where
  header : Header
  val : header.tag.type

/-- The value matched on is a field of a field. -/
@[noinline] def deepIndex (d : Deep) : Nat :=
  match d with
  | ⟨⟨.p, _⟩, v⟩ => P.ctorIdx v
  | ⟨⟨.q, _⟩, v⟩ => Q.ctorIdx v

@[noinline] def tryRun (f : Nat → Nat) : Option Nat :=
  if f 1 == 1 then none else some (f 2)

@[noinline] def constantP : Nat × P := (0, .a)

@[noinline] def constantQ : Nat × Q := (0, .b)

/-- The two lambdas capture constants, so Lean moves each call of `tryRun`
out into a closed term. The closed terms refer to the one function that Lean
lifted. The exported code has two functions and does not have the
computations of these closed terms, which take constructor indices too. -/
@[noinline] def closedIndex (n : Nat) : Nat :=
  let v := constantP.2
  let w := constantQ.2
  (tryRun (fun j => v.ctorIdx + j + 7)).ctorIdx
    + 100 * (tryRun (fun j => w.ctorIdx + j + 7)).ctorIdx + n

/-- The match is in a local function that Lean compiles to a join point.
The rerun has one more join point, for the code that follows the match. -/
@[noinline] def joinedIndex (b : Bool) (x y : Dyn) (n : Nat) : Nat :=
  let go (z : Dyn) :=
    (match z with
     | ⟨.p, v⟩ => P.ctorIdx v
     | ⟨.q, v⟩ => Q.ctorIdx v) + n
  if b then go x else go y

/-- A declaration that calls the declarations above. -/
def allIndices (p : P) (q : Q) : List Nat :=
  [liftP (0, p), liftQ (0, q), liftBoth (0, p) (0, q), liftedP (1, p),
   liftedQ (1, q), dynIndex ⟨.p, p⟩, dynIndex ⟨.q, q⟩, evenIndex ⟨.p, p⟩ 4,
   evenIndex ⟨.q, q⟩ 2, evenIndex ⟨.q, q⟩ 3, plusIndex ⟨.p, p⟩ 3,
   plusIndex ⟨.q, q⟩ 4, deepIndex ⟨⟨.p, 0⟩, p⟩, deepIndex ⟨⟨.q, 0⟩, q⟩,
   joinedIndex true ⟨.p, p⟩ ⟨.q, q⟩ 3, joinedIndex false ⟨.p, p⟩ ⟨.q, q⟩ 3]

def main : IO Unit := do
  for p in ps, q in qs do
    IO.println (allIndices p q)
  IO.println [closedIndex 0, closedIndex 1, closedIndex 2]
