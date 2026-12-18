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
import Lean.Expr

/-! The debugging printer on binders whose names end with `_hyg`, as names
with macro scopes do, but that have no `_@` component. When the body of such
a binder uses the name of the binder, the printer renames the binder with
`Name.appendIndexAfter`, which panics for such a name and treats the name as
anonymous. -/

open Lean

def names : List Name :=
  [ .str `a "_hyg", .num (.str `a "_hyg") 5, .str .anonymous "_hyg",
    -- With a numeric component before `_hyg`, another function panics.
    .str (.num `a 1) "_hyg", .num (.str (.str (.num `a 1) "b") "_hyg") 2,
    .num (.str (.num .anonymous 7) "_hyg") 3,
    -- Names with `_@`, for which nothing panics.
    .str (.str (.str `a "_@") "b") "_hyg", addMacroScope `M `x 1 ]

/-- Terms with a binder named `n` whose body uses `n` as a free variable, so
that the printer renames the binder. In the last term the body also uses
the first name that the printer tries. -/
def clashes (n : Name) : List Expr :=
  let body : Expr := .app (.bvar 0) (.fvar ⟨n⟩)
  [ .lam n (.sort .zero) body .default,
    .forallE n (.sort .zero) body .implicit,
    .letE n (.sort .zero) (.bvar 3) body false,
    .lam n (.sort .zero) (.app body (.fvar ⟨`_1⟩)) .default ]

def main : IO Unit := do
  for n in names do
    for e in clashes n do
      IO.println e.dbgToString
