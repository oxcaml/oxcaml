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

import Indextypesdefs

/-! Constructor indices whose type the mono code of Lean's compiler does not
show in the type of any variable, and constructor indices of every kind of
type and of declaration. The exporter takes the type of each index from a
rerun of Lean's mono passes (see lean/tools/LcnfExport/Rerun.lean). -/

inductive Mixed where
  | none
  | one (n : Nat)
  | some
  | two (a b : Nat)
  deriving Inhabited

def mixedOf (n : Nat) : Mixed :=
  match n % 4 with
  | 0 => .none
  | 1 => .one n
  | 2 => .some
  | _ => .two n (n + 1)

/-! ### A type that the mono code has lost -/

class Source (α : Type) where
  get : Nat → α

instance : Source Mixed := ⟨mixedOf⟩

@[noinline, nospecialize] def fetch {α : Type} [Source α] (n : Nat) : α :=
  Source.get n

/-- The type parameter of `fetch` is determined only by an instance. -/
@[noinline] def fetchedIndex (n : Nat) : Nat := (fetch (α := Mixed) n).ctorIdx

/-- The same, in a function of Lean's library that Lean specialises. -/
def fetchedIndices (ns : List Nat) : List Nat :=
  ns.map fun n => (fetch (α := Mixed) n).ctorIdx

@[noinline] def castTo {α β : Type} (h : α = β) (x : α) : β := h ▸ x

/-- The type parameter of `castTo` is determined only by a proof. -/
@[noinline] def castIndex (m : Mixed) : Nat :=
  (castTo (β := Mixed) rfl m).ctorIdx

structure Proto where
  Out : Type

def mixed : Proto := ⟨Mixed⟩

structure Step (P : Proto) where
  n : Nat
  out : P.Out

@[noinline] def applyTo (f : Step mixed → Nat) (s : Step mixed) : Nat := f s

/-- The type of the field is computed from a value. The field is read in a
lambda that Lean neither inlines nor specialises. -/
def stepIndex (s : Step mixed) (k : Nat) : Nat :=
  applyTo (fun t => let m : Mixed := t.out; m.ctorIdx + k) s

class Score (α : Type) where
  score : α → Nat

instance : Score (Step mixed) := ⟨fun c => let m : Mixed := c.out; m.ctorIdx⟩

/-- The same, in a method of an instance. -/
@[noinline] def scoreIndex (c : Step mixed) : Nat := Score.score c

def next : Mixed → Option Mixed
  | .none => some (.one 1)
  | .one _ => some .some
  | .some => some (.two 1 2)
  | .two .. => some .none

/-- The array that is mapped is the result of `mapM` in a monad. -/
def nextIndices (xs : Array Mixed) : Array Nat :=
  match xs.mapM next with
  | some ys => ys.map (·.ctorIdx)
  | none => #[]

/-- The array that is mapped is the result of a function that Lean
specialised. -/
def filteredIndices (xs : Array Mixed) : Array Nat :=
  (xs.filter fun m => m.ctorIdx != 0).map (·.ctorIdx)

@[inline] def lastEven (xs : List Mixed) : Mixed := Id.run do
  let mut best := Mixed.some
  let mut n := 0
  for x in xs do
    if n % 2 == 0 then best := x
    n := n + 1
  return best

@[inline] def lastIndex (xs : List Mixed) : Nat := (lastEven xs).ctorIdx

/-- The value is the variable of a loop, in a function that Lean inlines. -/
@[noinline] def lastIndices (xs : List Mixed) : Nat :=
  lastIndex xs + 10 * lastIndex xs

/-- The values are constants, so Lean moves the computations of the indices
out of the function. One is the result of `runST`, the other a field of the
head of a list of pairs. -/
@[noinline] def closedIndices (j : Nat) : Nat :=
  j + 10 * (runST fun σ => do
        let r ← (ST.mkRef (mixedOf 3) : ST σ (ST.Ref σ Mixed))
        r.get).ctorIdx
    + 100 * [(1, mixedOf 1)].head!.2.ctorIdx

/-! ### Every kind of type

Lean compiles the constructor index of a type with one constructor, and of
`Nat` and `Int`, without `getObjTagNat`. -/

inductive Colour where
  | red | green | blue

structure Pair where
  a : Nat
  b : Nat

structure Wrapper where
  val : Mixed

private inductive Hidden where
  | a
  | b (n : Nat)

inductive Tree where
  | leaf
  | node (children : List Tree)
  | tip (n : Nat)

mutual
inductive Even where
  | zero
  | succ (o : Odd)
inductive Odd where
  | one
  | succ (e : Even)
end

@[noinline] def colourIndex (c : Colour) : Nat := c.ctorIdx
@[noinline] def pairIndex (p : Pair) : Nat := p.ctorIdx
@[noinline] def wrapperIndex (w : Wrapper) : Nat :=
  10 * w.ctorIdx + w.val.ctorIdx
@[noinline] def boolIndex (b : Bool) : Nat := b.ctorIdx
@[noinline] def optionIndex (o : Option Nat) : Nat := o.ctorIdx
@[noinline] def listIndex (l : List Nat) : Nat := l.ctorIdx
@[noinline] def exceptIndex (e : Except String Nat) : Nat := e.ctorIdx
@[noinline] def sumIndex (s : Sum String Nat) : Nat := s.ctorIdx
@[noinline] def orderingIndex (o : Ordering) : Nat := o.ctorIdx
@[noinline] def nameIndex (n : Lean.Name) : Nat := n.ctorIdx
@[noinline] private def hiddenIndex (h : Hidden) : Nat := h.ctorIdx
@[noinline] def treeIndex (t : Tree) : Nat := t.ctorIdx
@[noinline] def evenIndex (e : Even) : Nat := e.ctorIdx
@[noinline] def oddIndex (o : Odd) : Nat := o.ctorIdx
@[noinline] def natIndex (n : Nat) : Nat := n.ctorIdx
@[noinline] def intIndex (i : Int) : Nat := i.ctorIdx
@[noinline] def arrayIndex (a : Array Nat) : Nat := a.ctorIdx

/-- `Decidable` has no `ctorIdx`, and the mono phase replaces it by `Bool`. -/
@[noinline] unsafe def decidableIndexImpl (n : Nat) : Nat :=
  getObjTagNat (inferInstance : Decidable (n = 1))

@[implemented_by decidableIndexImpl] def decidableIndex (n : Nat) : Nat :=
  if n = 1 then 1 else 0

/-- The type and the functions of another module. -/
@[noinline] def fruitIndices (n : Nat) : List Nat :=
  [(fruitOf n).ctorIdx, firstFruitIndex (some (fruitOf n)),
   firstFruitIndex none, fruitIndex (fruitOf (n + 1))]

/-! ### Every kind of declaration -/

@[inline] def inlineIndex (m : Mixed) : Nat := m.ctorIdx + 1

@[noinline] def noinlineIndex (m : Mixed) : Nat := m.ctorIdx + 2

@[specialize] def specialisedIndex (f : Mixed → Nat) (m : Mixed) : Nat :=
  f m + m.ctorIdx

@[export indextypes_exported] def exportedIndex (m : Mixed) : Nat :=
  m.ctorIdx + 3

@[never_extract, noinline] def countedIndex (m : Mixed) : Nat := m.ctorIdx + 4

/-- The two calls of a function marked `never_extract` stay two calls. -/
def countedTwice (m : Mixed) : Nat :=
  countedIndex m + countedIndex m + m.ctorIdx

@[noinline] def implIndex (m : Mixed) : Nat := m.ctorIdx + 5

@[implemented_by implIndex] def implementedIndex (m : Mixed) : Nat :=
  m.ctorIdx + 5

private def privateIndex (m : Mixed) : Nat := m.ctorIdx + 6

partial def partialIndex (m : Mixed) (n : Nat) : Nat :=
  if n == 0 then m.ctorIdx else partialIndex (mixedOf (n + m.ctorIdx)) (n - 1)

unsafe def unsafeIndexImpl (m : Mixed) : Nat := m.ctorIdx + 7

@[implemented_by unsafeIndexImpl] def unsafeIndex (m : Mixed) : Nat :=
  m.ctorIdx + 7

mutual
def evenStepIndex (m : Mixed) : Nat → Nat
  | 0 => m.ctorIdx
  | n + 1 => oddStepIndex (mixedOf n) n
def oddStepIndex (m : Mixed) : Nat → Nat
  | 0 => m.ctorIdx + 10
  | n + 1 => evenStepIndex (mixedOf n) n
end

def summedIndices (ms : List Mixed) : Nat := go ms 0
where
  go : List Mixed → Nat → Nat
    | [], acc => acc
    | m :: ms, acc => go ms (acc + m.ctorIdx)

class HasIndex (α : Type) where
  index : α → Nat

instance : HasIndex Mixed where
  index m := m.ctorIdx + 8

@[noinline] def instanceIndex (m : Mixed) : Nat := HasIndex.index m

set_option compiler.extract_closed false in
def optionIndices (m : Mixed) : Nat := m.ctorIdx + 10 * (mixedOf 2).ctorIdx

set_option compiler.small 0 in
def smallIndex (m : Mixed) : Nat := inlineIndex m + privateIndex m

def usedIndices (m : Mixed) : Nat :=
  inlineIndex m + specialisedIndex (fun x => x.ctorIdx * 2) m + privateIndex m

def main (args : List String) : IO Unit := do
  let k := args.length
  let ns := (List.range 5).map (· + k)
  IO.println (ns.map fetchedIndex, fetchedIndices ns)
  IO.println (ns.map fun n => castIndex (mixedOf n))
  IO.println (ns.map fun n => stepIndex ⟨n, mixedOf n⟩ k)
  IO.println (ns.map fun n => scoreIndex ⟨n, mixedOf n⟩)
  IO.println (nextIndices (ns.map mixedOf).toArray)
  IO.println (filteredIndices (ns.map mixedOf).toArray)
  IO.println (ns.map fun n => lastIndices [mixedOf n, .none, mixedOf (n + 1)])
  IO.println (ns.map closedIndices)
  IO.println (colourIndex .red, colourIndex .green, colourIndex .blue,
    pairIndex ⟨k, 1⟩, ns.map fun n => wrapperIndex ⟨mixedOf n⟩)
  IO.println (boolIndex (k == 0), boolIndex (k != 0), optionIndex none,
    optionIndex (some k), listIndex [], listIndex [k])
  IO.println (exceptIndex (.ok k), exceptIndex (.error "e"),
    sumIndex (.inl "a"), sumIndex (.inr k), orderingIndex (compare k 1),
    orderingIndex (compare k 0), orderingIndex (compare (k + 2) 1))
  IO.println (nameIndex .anonymous, nameIndex `a, nameIndex (.num `a k))
  IO.println (hiddenIndex .a, hiddenIndex (.b k), treeIndex .leaf,
    treeIndex (.node [.leaf]), treeIndex (.tip k), evenIndex .zero,
    evenIndex (.succ .one), oddIndex .one, oddIndex (.succ .zero))
  IO.println (natIndex k, natIndex (k + 5), intIndex 3, intIndex (-3),
    arrayIndex #[k], decidableIndex k, decidableIndex (k + 1))
  IO.println (ns.map fruitIndices)
  for n in ns do
    let m := mixedOf n
    IO.println [inlineIndex m, noinlineIndex m, specialisedIndex (·.ctorIdx) m,
      exportedIndex m, countedTwice m, implementedIndex m, privateIndex m,
      partialIndex m 3, unsafeIndex m, evenStepIndex m n, oddStepIndex m n,
      summedIndices [m, m], instanceIndex m, optionIndices m, smallIndex m,
      usedIndices m]
