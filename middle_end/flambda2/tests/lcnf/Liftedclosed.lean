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

attribute [never_extract] build

def main (args : List String) : IO Unit := do
  let mut sum := 0
  for i in [0:args.length + 3] do
    sum := sum + both (i, .b 1) (i, .b)
  IO.println sum
