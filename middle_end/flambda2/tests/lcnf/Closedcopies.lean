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

/-! Lean can store two closed terms of a module that have the same code. It
compiles the splitter of a `match` apart from the function that has the
`match`, and each of the two has closed terms for the literals of the
patterns. Each declaration refers to the closed terms that Lean used for
it. A closed term that is computed from another, such as `-3` from `3`, is
then found in the code of its declaration, and the module is exported. -/

@[noinline] def classify : Int → Nat
  | 5 => 1
  | -3 => 2
  | _ => 0

/-- The tactic `split` makes Lean generate the splitter of the `match` of
`classify`, and compile it. -/
theorem classify_le (i : Int) : classify i ≤ 2 := by
  unfold classify
  split <;> decide

@[noinline] def weigh (i : Int) : Nat :=
  dbg_trace "weighing {i}"
  classify i + 1

/-! Lean computes `weigh 3` once, in a closed term of `threeFirst` that
refers to a closed term for `3`, and `threeAgain` refers to the closed term
of `threeFirst`. The same holds for `weigh 5`. -/

@[noinline] def threeFirst (n : Nat) : Nat := weigh 3 + n

@[noinline] def threeAgain (n : Nat) : Nat := weigh 3 + 2 * n

@[noinline] def fiveFirst (n : Nat) : Nat := weigh 5 + n

@[noinline] def fiveAgain (n : Nat) : Nat := weigh 5 + 2 * n

/-! A closed term that is a scalar, and that a later declaration boxes.
Lean's code of `threeBoxed` refers to a boxed constant, and the code of the
boxed constant refers to the closed term of `threeScalar`. `threeBoxed`
therefore computes `weighScalar 3` once too. The same holds for
`weighScalar 5`. -/

@[noinline] def weighScalar (i : Int) : UInt64 :=
  dbg_trace "weighing the scalar {i}"
  (classify i + 1).toUInt64

@[noinline] def threeScalar (n : Nat) : UInt64 := weighScalar 3 + n.toUInt64

@[noinline] def fiveScalar (n : Nat) : UInt64 := weighScalar 5 + n.toUInt64

@[noinline] def threeBoxed (n : Nat) : Nat × UInt64 := (n, weighScalar 3)

@[noinline] def fiveBoxed (n : Nat) : Nat × UInt64 := (n, weighScalar 5)

/-- The scalars come first. Lean computes a boxed constant, and with it the
closed term that it boxes, when the module is initialised. The program
compiled by OxCaml computes it at its first use. -/
def main (args : List String) : IO Unit := do
  let n := args.length
  IO.println (threeScalar n, fiveScalar n)
  IO.println (threeBoxed n, fiveBoxed n)
  IO.println (threeBoxed (n + 1), fiveBoxed (n + 1))
  IO.println (classify 5)
  IO.println (classify (-3))
  IO.println (classify (Int.ofNat n))
  IO.println (threeFirst n)
  IO.println (threeFirst (n + 1))
  IO.println (threeAgain n)
  IO.println (threeAgain (n + 1))
  IO.println (fiveFirst n)
  IO.println (fiveFirst (n + 1))
  IO.println (fiveAgain n)
  IO.println (fiveAgain (n + 1))
