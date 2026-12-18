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

/-! [ptrEq], and the other comparisons of the addresses of two values, give
the results that they give in Lean. -/

/-! The values are created by actions, so that Lean's compiler cannot merge
two of them. -/

/-- A new string. Lean's library has one string for each small number, so the
number is made large. -/
@[noinline] def fresh (n : Nat) : BaseIO String := pure (toString (n + 1000))

@[noinline] def pair (n : Nat) (s : String) : BaseIO (Nat × String) :=
  pure (n, s)

/-- A natural number that is too large to be a scalar. -/
@[noinline] def large (n : Nat) : BaseIO Nat := pure (2 ^ 70 + n)

@[noinline] def small (n : Nat) : BaseIO Nat := pure (n + 5)

@[noinline] def absent (_ : Nat) : BaseIO (Option String) := pure none

unsafe def sameImpl {α : Type} (a b : α) : Bool := ptrEq a b

/-- Whether two values are the same object, or the same scalar. -/
@[implemented_by sameImpl]
def same {α : Type} (_ _ : α) : Bool := false

unsafe def differImpl {α : Type} (a b : α) : Bool :=
  ptrAddrUnsafe a != ptrAddrUnsafe b

/-- The negation of [same], from the negation of the comparison. -/
@[implemented_by differImpl]
def differ {α : Type} (_ _ : α) : Bool := false

unsafe def classifyImpl {α : Type} (a b : α) : Bool × Bool × Bool :=
  let x := ptrAddrUnsafe a
  let y := ptrAddrUnsafe b
  (x == y, x % 2 == 1, y % 2 == 1)

/-- The result of [same], and whether each value is a scalar. The addresses
are used again after the comparison. -/
@[implemented_by classifyImpl]
def classify {α : Type} (_ _ : α) : Bool × Bool × Bool := (false, false, false)

unsafe def sameListImpl {α : Type} (xs ys : List α) : Bool := ptrEqList xs ys

/-- [same] on the elements of two lists, by a function of Lean's library. -/
@[implemented_by sameListImpl]
def sameList {α : Type} (_ _ : List α) : Bool := false

def report {α : Type} (what : String) (a b : α) : IO Unit :=
  IO.println s!"{what}: {same a b} {differ a b} {classify a b}"

def main (args : List String) : IO Unit := do
  let n := args.length
  let x ← fresh n
  let y ← fresh n
  report "an object and itself" x x
  report "two objects with the same contents" x y
  let p ← pair n x
  let q ← pair n x
  report "a pair and itself" p p
  report "two pairs of the same fields" p q
  report "the fields of two pairs" p.2 q.2
  let a ← small n
  let b ← small n
  let c ← small (n + 1)
  report "a scalar and itself" a a
  report "two scalars with the same value" a b
  report "two scalars with different values" a c
  let l ← large n
  let m ← large n
  report "a large number and itself" l l
  report "two large numbers with the same value" l m
  report "a scalar and a large number" a l
  let empty ← absent n
  let empty' ← absent n
  report "a constructor without fields, twice" empty empty'
  report "a constructor without fields and one with a field" empty (some x)
  report "two Booleans with the same value" (n == 0) (n < 1)
  report "two Booleans with different values" (n == 0) (n > 0)
  IO.println s!"lists: {sameList [x, y] [x, y]} {sameList [x, y] [y, x]} \
    {sameList [a, l] [b, l]} {sameList [x] [x, y]}"
  -- Every object of an array with every other.
  let objects ← (Array.range 100).mapM fun i => fresh i
  let mut equal := 0
  for u in objects do
    for v in objects do
      if same u v then equal := equal + 1
  IO.println s!"equal among {objects.size} objects: {equal}"
