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

/-! A constant subterm of a function that the exporter takes from its rerun
of Lean's passes is computed once, as in Lean. The two functions passed to
`run` have the same mono code and take the constructor indices of two
types. Lean lifts them to one function, and the exporter exports `both` and
the two functions from the rerun (see lean/tools/LcnfExport/Rerun.lean).
Lean moved `(build 300).size` out of the lifted function before `build` was
marked `[never_extract]`. -/

inductive P where
  | a
  | b (n : Nat)
  | c

inductive Q where
  | a (n : Nat)
  | b
  | c

@[noinline] def build (n : Nat) : Array Nat :=
  dbgTrace s!"build {n}" fun _ => (List.range n).toArray

@[noinline] def run (f : Nat → Nat) : Nat := f 1 + f 2

@[noinline] def both (c : Nat × P) (d : Nat × Q) : Nat :=
  let v := c.2
  let w := d.2
  run (fun j => v.ctorIdx + j + (build 300).size)
    + 100 * run (fun j => w.ctorIdx + j + (build 300).size)

/-- The function passed to `run` has the mono code of the two functions of
`shared` below. Lean lifts it out of this declaration and uses it for all
three, so the closed terms for `(build 200).size` are those of a function
that Lean lifted out of an earlier declaration than `shared`. -/
@[noinline] def earlier (c : Nat × P) : Nat :=
  let v := c.2
  run (fun j => v.ctorIdx * j + (build 200).size)

@[noinline] def shared (c : Nat × P) (d : Nat × Q) : Nat :=
  let v := c.2
  let w := d.2
  run (fun j => v.ctorIdx * j + (build 200).size)
    + 100 * run (fun j => w.ctorIdx * j + (build 200).size)

/-- The constant subterm of the two functions of `cached` below. Lean
creates its closed terms for this declaration. -/
@[noinline] def prior (x : Nat) : Nat := x + (build 150).size

/-- The function that Lean lifted out of this declaration refers to the
closed terms of `prior`, which are named after neither of the two. -/
@[noinline] def cached (c : Nat × P) (d : Nat × Q) : Nat :=
  let v := c.2
  let w := d.2
  run (fun j => v.ctorIdx + j + (build 150).size)
    + 100 * run (fun j => w.ctorIdx + j + (build 150).size)

attribute [never_extract] build

@[noinline] def fold (f : Nat → Nat) : Nat :=
  dbgTrace "fold" fun _ => (List.range 100).foldl (· + f ·) 0

@[noinline] def constantP : Nat × P := (0, .c)

/-- Two functions with the same mono code and the indices of two types
again. The exporter exports `merged` from the rerun. -/
@[noinline] def merged (c : Nat × P) (d : Nat × Q) : Nat :=
  let v := c.2
  let w := d.2
  run (fun j => v.ctorIdx + j) + 100 * run (fun j => w.ctorIdx + j)

/-- Lean merged nothing here. The function passed to `fold` has the mono
code of the two above, so Lean uses the function that it lifted out of
`merged` for it. The exporter exports `table` from the code that Lean
stored, with the closed term into which Lean moved the call of `fold`. -/
@[noinline] def table (n : Nat) : Nat :=
  let v := constantP.2
  fold (fun j => v.ctorIdx + j) + n

def main (args : List String) : IO Unit := do
  let mut sum := 0
  for i in [0:args.length + 3] do
    sum := sum + both (i, .b 1) (i, .b)
  IO.println sum
  IO.println
    [earlier (0, .b 1), shared (0, .b 1) (0, .b), shared (0, .c) (0, .c)]
  IO.println [prior 0, cached (0, .b 1) (0, .b), cached (0, .c) (0, .c)]
  IO.println [merged (0, .a) (0, .a 1), merged (0, .b 1) (0, .b)]
  IO.println [table 0, table 1, table 2]
