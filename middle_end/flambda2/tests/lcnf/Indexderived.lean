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

import Indexderiveddefs

/-! Declarations whose names are those that the exporter would derive from
the names of functions that it creates. In each of `hygienic`, `hidden` and
`remote`, Lean lifts the two lambdas to one function, and the exporter
exports the declaration with two functions, to which it gives names (see
"Code that Lean merged" in lean/tools/LcnfExport/Rerun.lean). The lowering
derives the names of the boxed constants of such a function from its name,
before the macro scopes of a hygienic name. The program declares constants
under these derived names: in a macro, as private declarations, and in
another module. A program here prints the value of a boxed constant in place
of one of these constants if the exporter gives a function a name from which
one of them is derived. -/

inductive P where
  | a
  | b (n : Nat)
  | c

inductive Q where
  | a (n : Nat)
  | b
  | c

@[noinline] def run (f : UInt8 → Nat) : Nat := f 1 + f 2

@[noinline] def get (p : Nat × UInt32) : Nat := p.1 + p.2.toNat

macro "declareHygienic" test:ident : command => `(
  section
  @[noinline] def hygienic (x : Nat × P) (y : Nat × Q) : Nat :=
    let v := x.2
    let w := y.2
    run (fun j => get (v.ctorIdx + j.toNat, 777))
      + 100 * run (fun j => get (w.ctorIdx + j.toNat, 777))
  @[noinline] def hygienic._lam_1._boxed_const_1 : Nat := 99
  @[noinline] def hygienic._lam_0_1._boxed_const_1 : Nat := 101
  def $test : List Nat :=
    [hygienic (0, P.a) (0, Q.b), hygienic._lam_1._boxed_const_1,
     hygienic._lam_0_1._boxed_const_1]
  end)

declareHygienic hygienicResults

@[noinline] private def hidden (x : Nat × P) (y : Nat × Q) : Nat :=
  let v := x.2
  let w := y.2
  run (fun j => get (v.ctorIdx + j.toNat, 778))
    + 100 * run (fun j => get (w.ctorIdx + j.toNat, 778))

@[noinline] private def hidden._lam_1._boxed_const_1 : Nat := 97

@[noinline] private def hidden._lam_0_1._boxed_const_1 : Nat := 98

@[noinline] def remote (x : Nat × P) (y : Nat × Q) : Nat :=
  let v := x.2
  let w := y.2
  run (fun j => get (v.ctorIdx + j.toNat, 779))
    + 100 * run (fun j => get (w.ctorIdx + j.toNat, 779))

def main : IO Unit := do
  IO.println hygienicResults
  IO.println [hidden (0, P.a) (0, Q.b), hidden._lam_1._boxed_const_1,
    hidden._lam_0_1._boxed_const_1]
  IO.println [remote (0, P.a) (0, Q.b), remote._lam_1._boxed_const_1,
    remote._lam_0_1._boxed_const_1]
