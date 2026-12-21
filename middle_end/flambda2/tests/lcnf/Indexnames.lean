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

/-! Names of the program that look like the names that the exporter and
Lean's compiler make. The exporter reruns the declarations of a file outside
the module system under fresh names (see lean/tools/LcnfExport/Rerun.lean).
A program here prints a wrong index if a fresh name, or a name that the rerun
derives from one, is taken for a declaration of the program. -/

inductive P where
  | a
  | b (n : Nat)
  | c

inductive Q where
  | a (n : Nat)
  | b
  | c

def Ty : Bool → Type
  | true => P
  | false => Q

/-- A constant, and others whose names are a prefix that the exporter could
choose followed by the name of the first. The rerun of `score` must inline
the first. -/
@[inline] def cfg._override : Bool := true

@[inline] def rerun.cfg._override : Bool := false

@[inline] def rerun_1.cfg._override : Bool := false

@[noinline] def score (b : Bool) (x : Ty b) (h : b = cfg._override) : Nat :=
  Bool.casesOn (motive := fun b => Ty b → Nat) cfg._override
    (fun y => Q.ctorIdx y) (fun y => P.ctorIdx y) (h ▸ x)

/-- Types and functions whose names start as the fresh names do. -/
inductive rerun where
  | a
  | b (n : Nat)
  | c

inductive rerun_1 where
  | a (n : Nat)
  | b
  | c

@[noinline] def rerun.idx (x : rerun) : Nat := x.ctorIdx

@[noinline] def rerun_1.idx (x : rerun_1) : Nat := x.ctorIdx

@[noinline] def idx (x : Nat × rerun_1) : Nat := x.2.ctorIdx

@[noinline] def app (f : α → Nat) (x : α) : Nat := f x

/-- A declaration of the program that is named as the function that Lean
lifts out of `lifted`, which takes the index of another type. -/
@[noinline] def lifted._lam_0 (y : Ty true) : Nat := P.ctorIdx y + 1

@[noinline] def lifted (x : Ty false) : Nat :=
  app (fun (y : Ty false) => Q.ctorIdx y + 1) x

@[noinline] def run8 (f : UInt8 → Nat) : Nat := f 1 + f 2

/-- Lean lifts the two lambdas to one function, and the exporter exports the
declaration with two functions, to which it gives names (see "Code that Lean
merged" in Rerun.lean). A partial application of a function with a scalar
parameter calls its boxed version, whose name is that of the function with a
suffix. The declaration that follows has that name for the name that the
second function would have. -/
@[noinline] def boxed (x : Nat × P) (y : Nat × Q) : Nat :=
  let v := x.2
  let w := y.2
  run8 (fun j => v.ctorIdx + j.toNat)
    + 100 * run8 (fun j => w.ctorIdx + j.toNat)

@[noinline] def boxed._lam_1._boxed (x : Q) (n : Nat) : Nat :=
  x.ctorIdx + n + 42

def main : IO Unit := do
  IO.println [score true P.a rfl, score true (P.b 1) rfl, score true P.c rfl]
  IO.println [rerun.idx .a, rerun.idx (.b 1), rerun.idx .c]
  IO.println [rerun_1.idx (.a 1), rerun_1.idx .b, rerun_1.idx .c]
  IO.println [idx (0, .a 1), idx (0, .b), idx (0, .c)]
  IO.println [lifted._lam_0 P.a, lifted._lam_0 (P.b 1), lifted._lam_0 P.c]
  IO.println [lifted (Q.a 1), lifted Q.b, lifted Q.c]
  IO.println [boxed (0, P.a) (0, Q.b), boxed (0, P.c) (0, Q.a 1),
    boxed._lam_1._boxed Q.b 1]
