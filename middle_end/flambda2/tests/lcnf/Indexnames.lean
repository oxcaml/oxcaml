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

@[inline] def _rerun.cfg._override : Bool := false

@[inline] def _rerun_1.cfg._override : Bool := false

@[noinline] def score (b : Bool) (x : Ty b) (h : b = cfg._override) : Nat :=
  Bool.casesOn (motive := fun b => Ty b → Nat) cfg._override
    (fun y => Q.ctorIdx y) (fun y => P.ctorIdx y) (h ▸ x)

/-- Types and functions whose names start as the fresh names do. -/
inductive _rerun where
  | a
  | b (n : Nat)
  | c

inductive _rerun_1 where
  | a (n : Nat)
  | b
  | c

@[noinline] def _rerun.idx (x : _rerun) : Nat := x.ctorIdx

@[noinline] def _rerun_1.idx (x : _rerun_1) : Nat := x.ctorIdx

@[noinline] def idx (x : Nat × _rerun_1) : Nat := x.2.ctorIdx

@[noinline] def app (f : α → Nat) (x : α) : Nat := f x

/-- A declaration of the program that is named as the function that Lean
lifts out of `lifted`, which takes the index of another type. -/
@[noinline] def lifted._lam_0 (y : Ty true) : Nat := P.ctorIdx y + 1

@[noinline] def lifted (x : Ty false) : Nat :=
  app (fun (y : Ty false) => Q.ctorIdx y + 1) x

def main : IO Unit := do
  IO.println [score true P.a rfl, score true (P.b 1) rfl, score true P.c rfl]
  IO.println [_rerun.idx .a, _rerun.idx (.b 1), _rerun.idx .c]
  IO.println [_rerun_1.idx (.a 1), _rerun_1.idx .b, _rerun_1.idx .c]
  IO.println [idx (0, .a 1), idx (0, .b), idx (0, .c)]
  IO.println [lifted._lam_0 P.a, lifted._lam_0 (P.b 1), lifted._lam_0 P.c]
  IO.println [lifted (Q.a 1), lifted Q.b, lifted Q.c]
