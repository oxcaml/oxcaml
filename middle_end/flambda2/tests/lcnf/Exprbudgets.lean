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

/-! Budgeted equality of expressions. The test checks the cost charged for
metadata, particularly syntax, and budgets beyond the range of a signed
machine word. -/

open Lean

@[noinline] def text (n : Nat) (c : Char) : String := "".pushn c n

def info (n : Nat) : SourceInfo :=
  .original (text n ' ').toRawSubstring ⟨n⟩
    (text 3 '\n').toRawSubstring ⟨n + 5⟩

/-- Syntax of every shape, built afresh from `n`. -/
@[noinline] def syntaxes (n : Nat) : List (String × Syntax) :=
  [("missing", .missing),
   ("atom", .atom .none (text n 'x')),
   ("long atom", .atom .none (text (n + 250) 'x')),
   ("atom with positions", .atom (info n) (text n 'x')),
   ("synthetic atom", .atom (.synthetic ⟨n⟩ ⟨n + 1⟩) (text n 'x')),
   ("ident", .ident .none (text n 'i').toRawSubstring
      (.str (.num (.str .anonymous (text n 'a')) n) (text n 'b'))
      [.namespace (.str .anonymous (text n 'c')),
       .decl (.str .anonymous (text n 'd')) [text n 'e', text n 'f']]),
   ("node", .node (info n) (.str .anonymous (text n 'k'))
      #[.atom .none (text n 'y'), .missing, .atom .none (text n 'z'),
        .node .none `l #[]])]

@[noinline] def values (n : Nat) : List (String × DataValue) :=
  [("string", .ofString (text (n + 10) 's')), ("nat", .ofNat (n + 2 ^ 70)),
   ("int", .ofInt (-(n : Int) - 2 ^ 70)),
   ("name", .ofName (.str .anonymous (text n 'n'))),
   ("bool", .ofBool (n > 2))]
    ++ (syntaxes n).map fun (what, s) => (what, .ofSyntax s)

def wrap (v : DataValue) : Expr :=
  .mdata (KVMap.empty.insert `key v) (.bvar 0)

def showLBool : LBool → String
  | .true => "true"
  | .false => "false"
  | .undef => "undef"

/-- The least budget under which the comparison is decided, if below 2000. -/
def threshold (compare : USize → BaseIO LBool) : BaseIO String := do
  for budget in [0:2000] do
    let r ← compare budget.toUSize
    if r != .undef then return s!"{showLBool r} from {budget}"
  return "undecided"

def main : IO Unit := do
  -- The sizes come from references, so that the two sides share nothing.
  let size₁ ← IO.mkRef 6
  let size₂ ← IO.mkRef 6
  let as := values (← size₁.get)
  let bs := values (← size₂.get)
  for (what, a) in as, (_, b) in bs do
    let a := wrap a
    let b := wrap b
    IO.println s!"{what}: eqv {← threshold (a.eqvBudgeted b)}, \
      equal {← threshold (a.equalBudgeted b)}, \
      same {← threshold (a.eqvBudgeted a)}"
  -- Different values of each kind compared with one another.
  for (what, a) in as do
    let decided ← bs.mapM fun (_, b) =>
      return showLBool (← (wrap a).eqvBudgeted (wrap b) 100000)
    IO.println s!"{what}: {decided}"
  -- Terms of different kinds with the same hash are found to differ before
  -- anything is charged.
  let a : Expr := .app (.bvar 9338) (.bvar 0)
  let b : Expr := .mdata {} (.bvar 40513)
  IO.println s!"collision: {a.hash == b.hash} \
    {showLBool (← a.eqvBudgeted b 0)} {showLBool (← a.equalBudgeted b 0)}"
  -- Big budgets.
  let (_, a) := as[2]!
  let (_, b) := bs[2]!
  for budget in [2 ^ 31, 2 ^ 62 - 1, 2 ^ 62, 2 ^ 63 - 1, 2 ^ 63, 2 ^ 63 + 1,
      2 ^ 64 - 1] do
    IO.println s!"budget {budget}: \
      {showLBool (← (wrap a).eqvBudgeted (wrap b) (USize.ofNat budget))}"
