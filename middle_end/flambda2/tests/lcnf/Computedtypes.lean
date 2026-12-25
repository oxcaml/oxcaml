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

/-! Constructor indices of values whose type the program computes from a
value, such as a field of a structure that takes a value as a parameter. -/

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

structure Proto where
  Out : Type

abbrev paints : Proto := ⟨Paint⟩

def shapes : Proto := ⟨Shape⟩

structure Step (P : Proto) where
  n : Nat
  out : P.Out

def isGreen (s : Step paints) : Bool :=
  decide ((s.out : Paint) = .green)

def isSquare (s : Step shapes) : Bool :=
  let shape : Shape := s.out
  decide (shape = .square)

def shapeIndex (s : Step shapes) : Nat :=
  (s.out : Shape).ctorIdx

/-! The structure is the result of a call. -/

@[noinline] def shapeStep (n : Nat) : Step shapes := ⟨n, shapeOf n⟩

def madeIndex (n : Nat) : Nat :=
  ((shapeStep n).out : Shape).ctorIdx

def letIndex (n : Nat) : Nat :=
  let s : Step shapes := if n % 2 == 0 then shapeStep n else shapeStep (n + 1)
  (s.out : Shape).ctorIdx + s.n

/-! The structure is the result of a function that takes the value as a
parameter. -/

@[noinline] def Step.bump {P : Proto} (s : Step P) : Step P :=
  { s with n := s.n + 1 }

@[noinline] def Step.get {P : Proto} (s : Step P) : P.Out := s.out

@[noinline] def firstStep {P : Proto} (steps : List (Step P)) (s : Step P) :
    Step P :=
  steps.headD s

def bumpedIndex (s : Step shapes) : Nat :=
  let shape : Shape := s.bump.out
  shape.ctorIdx + s.bump.n

def getIndex (s : Step shapes) : Nat :=
  let shape : Shape := s.bump.get
  shape.ctorIdx

def firstIndex (steps : List (Step shapes)) (s : Step shapes) : Nat :=
  let shape : Shape := (firstStep steps s).out
  shape.ctorIdx

/-! The field is the argument of a function that Lean calls without its
unused parameter. -/

@[noinline] def keep {α : Type} (a _b : α) : α := a

def keptIndex (s : Step shapes) : Nat :=
  (keep (s.out : Shape) s.out).ctorIdx

/-! The structure is the result of a call with constant arguments, which
Lean computes once, in a constant of its own. -/

def constantIndex (n : Nat) : Nat :=
  let shape : Shape := (shapeStep 7).get
  shape.ctorIdx + n

/-! The structure is an element of an array. The function of the library
that maps an array treats it as an array of another type while it replaces
the elements. -/

def indices (steps : Array (Step shapes)) : Array Nat :=
  steps.map fun s =>
    let shape : Shape := s.out
    shape.ctorIdx

/-! The structure is an element of a list, in a function that Lean
specialises. -/

abbrev Steps := List (Step shapes)

def countSquares (steps : Steps) : Nat :=
  let squares := steps.filter fun s =>
    let shape : Shape := s.out
    decide (shape = .square)
  squares.length

def sumIndices (steps : List (Step shapes)) : Nat :=
  steps.foldl (init := 0) fun sum s =>
    let shape : Shape := s.out
    sum * 4 + shape.ctorIdx

/-! The structure is a field. -/

structure Outer where
  inner : Step shapes
  tag : Nat

def innerIndex (o : Outer) : Nat :=
  (o.inner.out : Shape).ctorIdx + o.tag

def pairIndex (p : Nat × Step shapes) : Nat :=
  (p.2.out : Shape).ctorIdx + p.1

/-! The type is computed by a function. -/

def Kind : Bool → Type
  | true => Shape
  | false => Paint

structure Holder (b : Bool) where
  n : Nat
  val : Kind b

def holderIndex (h : Holder true) : Nat :=
  (h.val : Shape).ctorIdx

def holderIsBlue (h : Holder false) : Bool :=
  let paint : Paint := h.val
  decide (paint = .blue)

/-! The type depends on a value that the code matches on. In each
alternative of the match, the value is a constructor, and the type is
known. -/

def kindIndex (b : Bool) (x : Kind b) : Nat :=
  match b, x with
  | true, shape => Shape.ctorIdx shape
  | false, paint => Paint.ctorIdx paint + 10

inductive Tag where
  | shape | paint | number

def Tag.ty : Tag → Type
  | .shape => Shape
  | .paint => Paint
  | .number => Nat

def tagIndex : (t : Tag) → t.ty → Nat
  | .shape, shape => Shape.ctorIdx shape
  | .paint, paint => Paint.ctorIdx paint + 10
  | .number, n => Nat.add n 20

def sigmaIndex (p : (t : Tag) × t.ty) : Nat :=
  match p with
  | ⟨.shape, shape⟩ => Shape.ctorIdx shape
  | ⟨.paint, paint⟩ => Paint.ctorIdx paint + 10
  | ⟨.number, n⟩ => Nat.add n 20

/-! The type is a structure with one field, which Lean compiles to that
field. -/

structure Wrapped where
  shape : Shape

def wrappeds : Proto := ⟨Wrapped⟩

def wrappedIndex (s : Step wrappeds) : Nat :=
  (s.out : Wrapped).shape.ctorIdx

structure Single (P : Proto) where
  out : P.Out

def singleIndex (s : Single shapes) : Nat :=
  (s.out : Shape).ctorIdx

/-! The type is one that the runtime implements, or a type of Lean's
library. -/

def nats : Proto := ⟨Nat⟩

def natIndex (s : Step nats) : Nat :=
  (s.out : Nat).ctorIdx

def options : Proto := ⟨Option Shape⟩

def optionIndex (s : Step options) : Nat :=
  match (s.out : Option Shape) with
  | none => 7
  | some shape => shape.ctorIdx

def optionIsSquare (s : Step options) : Bool :=
  let shape : Option Shape := s.out
  decide (shape = some .square)

def main (args : List String) : IO Unit := do
  let n := 8 + args.length
  let range := List.range n
  IO.println s!"green: {range.map fun i => isGreen ⟨i, paintOf i⟩}"
  IO.println s!"square: {range.map fun i => isSquare ⟨i, shapeOf i⟩}"
  IO.println s!"index: {range.map fun i => shapeIndex ⟨i, shapeOf i⟩}"
  IO.println s!"made: {range.map madeIndex}"
  IO.println s!"constant: {range.map constantIndex}"
  IO.println s!"let: {range.map letIndex}"
  IO.println s!"bumped: {range.map fun i => bumpedIndex ⟨i, shapeOf i⟩}"
  IO.println s!"get: {range.map fun i => getIndex ⟨i, shapeOf i⟩}"
  IO.println s!"kept: {range.map fun i => keptIndex ⟨i, shapeOf i⟩}"
  IO.println s!"first: {range.map fun i =>
    firstIndex [⟨i, shapeOf (i + 1)⟩] ⟨i, shapeOf i⟩}"
  let steps : Steps := range.map fun i => ⟨i, shapeOf i⟩
  IO.println s!"indices: {indices steps.toArray}"
  IO.println s!"squares: {countSquares steps} {sumIndices steps}"
  IO.println s!"inner: {range.map fun i => innerIndex ⟨⟨i, shapeOf i⟩, 10⟩}"
  IO.println s!"pair: {range.map fun i => pairIndex (10, ⟨i, shapeOf i⟩)}"
  IO.println s!"holder: {range.map fun i => holderIndex ⟨i, shapeOf i⟩}"
  IO.println s!"blue: {range.map fun i => holderIsBlue ⟨i, paintOf i⟩}"
  IO.println s!"kind: {range.map fun i =>
    (kindIndex true (shapeOf i), kindIndex false (paintOf i))}"
  IO.println s!"tag: {range.map fun i =>
    (tagIndex .shape (shapeOf i), tagIndex .paint (paintOf i),
      tagIndex .number i)}"
  IO.println s!"sigma: {range.map fun i =>
    (sigmaIndex ⟨.shape, shapeOf i⟩, sigmaIndex ⟨.paint, paintOf i⟩,
      sigmaIndex ⟨.number, i⟩)}"
  IO.println s!"wrapped: {range.map fun i => wrappedIndex ⟨i, ⟨shapeOf i⟩⟩}"
  IO.println s!"single: {range.map fun i => singleIndex ⟨shapeOf i⟩}"
  IO.println s!"nat: {range.map fun i => natIndex ⟨i, i % 3⟩}"
  IO.println s!"option: {range.map fun i =>
    optionIndex ⟨i, if i % 5 == 0 then none else some (shapeOf i)⟩}"
  IO.println s!"some square: {range.map fun i =>
    optionIsSquare ⟨i, if i % 5 == 0 then none else some (shapeOf i)⟩}"
