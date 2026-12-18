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

/-! User inductive types, structures, matching with defaults, mutual
recursion. -/

/-- Returns its argument. Lean's compiler does not inline this function, so
it cannot compute at compile time a result that depends on a call of it. -/
@[noinline] def input {α : Type} (a : α) : α := a

inductive Colour where
  | red | green | blue | black | white

def Colour.name : Colour → String
  | .red => "red"
  | .green => "green"
  | _ => "other"

inductive Shape where
  | point
  | circle (radius : Nat)
  | rect (width height : Nat)
  | empty
  | tri (a b c : Nat)

def Shape.area : Shape → Nat
  | .point => 0
  | .circle r => 3 * r * r
  | .rect w h => w * h
  | .empty => 0
  | .tri a b _ => a * b / 2

def Shape.isDegenerate : Shape → Bool
  | .point | .empty => true
  | _ => false

inductive Expr where
  | lit (n : Nat)
  | add (a b : Expr)
  | mul (a b : Expr)
  | neg (a : Expr)

def Expr.eval : Expr → Int
  | .lit n => n
  | .add a b => a.eval + b.eval
  | .mul a b => a.eval * b.eval
  | .neg a => - a.eval

mutual
  def isEven : Nat → Bool
    | 0 => true
    | n + 1 => isOdd n
  def isOdd : Nat → Bool
    | 0 => false
    | n + 1 => isEven n
end

structure Point where
  x : Nat
  y : Nat

def Point.swap (p : Point) : Point := { x := p.y, y := p.x }

def firstOr (xs : List Nat) (d : Nat) : Nat :=
  match xs with
  | [] => d
  | x :: _ => x

def lookup (k : Nat) : List (Nat × String) → Option String
  | [] => none
  | (k', v) :: rest => if k == k' then some v else lookup k rest

def showOpt : Option String → String
  | none => "none"
  | some s => "some " ++ s

def results : List String :=
  let shapes := [Shape.point, .circle 2, .rect 3 4, .empty, .tri 3 4 5]
  let e := Expr.add (.lit 2) (.mul (.lit 3) (.neg (.lit 4)))
  let p := (Point.mk 1 2).swap
  let table := [(1, "one"), (2, "two")]
  [ Colour.red.name, Colour.green.name, Colour.white.name,
    toString (shapes.map Shape.area),
    toString (shapes.map Shape.isDegenerate),
    toString e.eval,
    toString (isEven 10), toString (isOdd 10),
    toString p.x ++ "," ++ toString p.y,
    toString (firstOr (input []) 7), toString (firstOr (input [5, 6]) 7),
    showOpt (lookup 2 table), showOpt (lookup 3 table) ]
