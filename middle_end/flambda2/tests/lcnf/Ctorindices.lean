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

/-! Constructor indices of values whose type the compiler has erased, such as
fields of polymorphic constructors and structures, compared with derived
equality. -/

inductive Paint where
  | red | green | blue
  deriving DecidableEq, BEq

inductive Shape where
  | dot
  | circle (r : Nat)
  | square
  | rect (w h : Nat)
  deriving DecidableEq, BEq

structure Tagged (α : Type) where
  label : String
  val : α

def paintOf (n : Nat) : Paint :=
  match n % 3 with
  | 0 => .red
  | 1 => .green
  | _ => .blue

def shapeOf (n : Nat) : Shape :=
  match n % 4 with
  | 0 => .dot
  | 1 => .circle n
  | 2 => .square
  | _ => .rect n (n + 1)

def isGreen (x : Nat × Paint) : Bool :=
  x.2 == .green

def countBlue (xs : List (Nat × Paint)) : Nat :=
  (xs.filter fun x => decide (x.2 = .blue)).length

def countSquares (xs : List (Nat × Shape)) : Nat :=
  (xs.filter fun x => decide (x.2 = .square)).length

def countSame (xs : List (Shape × Shape)) : Nat :=
  (xs.filter fun x => decide (x.1 = x.2)).length

def taggedDots (xs : List (Tagged Shape)) : List String :=
  (xs.filter fun t => decide (t.val = .dot)).map (·.label)

def someRect (xs : List (Option Shape)) : Nat :=
  (xs.filter fun o => o == some (.rect 3 4)).length

def sumIndices (xs : List (Nat × Shape)) : Nat :=
  xs.foldl (fun acc x => acc * 4 + x.2.ctorIdx) 0

def taggedIndices (xs : List (Tagged Shape)) : List Nat :=
  xs.map fun t => t.val.ctorIdx

/-! The elements of an array that a function of the library maps. That
function stores the elements at another type while it replaces them. -/

def shapeIndices (xs : Array Shape) : Array Nat :=
  xs.map (·.ctorIdx)

def paintsOf (xs : Array Shape) : Array Paint :=
  xs.map fun s =>
    if s.ctorIdx == 2 then .green else if s.ctorIdx == 3 then .blue else .red

def taggedShapes (xs : Array (Tagged Shape)) : Array Nat :=
  xs.map fun t => t.val.ctorIdx + t.label.length

/-! The elements of an array that the same function of the library has
returned. The elements of the first result may have another type than those
of the argument. -/

def nextShape : Shape → Shape
  | .dot => .circle 1
  | .circle _ => .square
  | .square => .rect 1 2
  | .rect .. => .dot

def shiftedIndices (xs : Array Shape) : Array Nat :=
  (xs.map nextShape).map (·.ctorIdx)

def madeIndices (xs : Array Nat) : Array Nat :=
  (xs.map shapeOf).map (·.ctorIdx)

def greens (xs : Array Shape) : Array Bool :=
  (xs.map fun s => paintOf s.ctorIdx).map fun p => decide (p = .green)

def thriceIndices (xs : Array Nat) : Array Nat :=
  ((xs.mapIdx fun i x => shapeOf (i + x)).map nextShape).map (·.ctorIdx)

def nestedIndices (xs : Array (Array Shape)) : Array (Array Nat) :=
  xs.map fun ys => (ys.map nextShape).map (·.ctorIdx)

/-! The result of a function whose type parameter only an instance of
`Inhabited` determines. In the code that Lean stores for a function marked
`@[inline]`, `panic` is such a function. -/

instance : Inhabited Shape := ⟨.dot⟩

@[inline] def optionIndex (s : Option Shape) : Nat := s.get!.ctorIdx

@[inline] def headIndex (xs : List Shape) : Nat := xs.head!.ctorIdx

/-! The argument of a function that takes a structure with one field, which
Lean compiles to that field. -/

structure Wrap (α : Type) where
  val : α

@[noinline] def unwrap {α : Type} (w : Wrap α) : α := w.val

def unwrappedIndices (xs : List Shape) : List Nat :=
  xs.map fun s => (unwrap ⟨s⟩).ctorIdx

/-! The result of `runST`, whose parameter has a type that depends on the
state. -/

def refIndex (s : Shape) : Nat :=
  (runST fun σ => do
    let r ← (ST.mkRef s : ST σ (ST.Ref σ Shape))
    r.get).ctorIdx

/-! The result of a function that Lean calls without its unused parameter,
applied to an element of a mapped array. -/

@[noinline] def pick {α : Type} (a _b : α) : α := a

def pickedIndices (xs : Array Shape) : Array Nat :=
  xs.map fun s => (pick s s).ctorIdx

def main (args : List String) : IO Unit := do
  let n := 30 + args.length
  let paints := (List.range n).map fun i => (i, paintOf i)
  let shapes := (List.range n).map fun i => (i, shapeOf i)
  IO.println s!"green: {(paints.filter isGreen).length}"
  IO.println s!"blue: {countBlue paints}"
  IO.println s!"squares: {countSquares shapes}"
  let pairs := (List.range n).map fun i => (shapeOf i, shapeOf (i * 5))
  IO.println s!"same: {countSame pairs}"
  let tagged : List (Tagged Shape) :=
    (List.range 9).map fun i => { label := s!"t{i}", val := shapeOf i }
  IO.println s!"dots: {taggedDots tagged}"
  IO.println s!"indices: {sumIndices shapes} {taggedIndices tagged}"
  let opts := (List.range n).map fun i =>
    if i % 2 == 0 then none else some (shapeOf i)
  IO.println s!"rects: {someRect (opts ++ [some (.rect 3 4)])}"
  let shapeArray := shapes.toArray.map (·.2)
  IO.println s!"mapped: {shapeIndices shapeArray}"
  IO.println s!"paints: {(paintsOf shapeArray).map (·.ctorIdx)}"
  IO.println s!"tagged: {taggedShapes tagged.toArray}"
  IO.println s!"option: {shapeArray.toList.map fun s => optionIndex (some s)}"
  IO.println s!"head: {shapeArray.toList.map fun s => headIndex [s]}"
  IO.println s!"unwrapped: {unwrappedIndices shapeArray.toList}"
  IO.println s!"ref: {shapeArray.toList.map refIndex}"
  IO.println s!"picked: {pickedIndices shapeArray}"
  IO.println s!"shifted: {shiftedIndices shapeArray}"
  IO.println s!"made: {madeIndices (Array.range 9)}"
  IO.println s!"greens: {greens shapeArray}"
  IO.println s!"thrice: {thriceIndices (Array.range 9)}"
  IO.println s!"nested: {nestedIndices #[shapeArray, #[.square, .dot]]}"
