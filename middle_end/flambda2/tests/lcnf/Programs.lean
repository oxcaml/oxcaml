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

import Std.Data.HashMap
import Std.Data.TreeMap

/-! Larger programs: hash maps, tree maps, monads, type classes, mutual
recursion, exceptions and an expression evaluator. -/

open Std

inductive Expr where
  | num (n : Int)
  | var (name : String)
  | add (a b : Expr)
  | mul (a b : Expr)
  | neg (a : Expr)
  | letE (name : String) (value body : Expr)
  deriving Repr, BEq, Hashable

def eval (env : HashMap String Int) : Expr → Except String Int
  | .num n => pure n
  | .var x =>
    match env[x]? with
    | some v => pure v
    | none => throw s!"unbound {x}"
  | .add a b => do pure ((← eval env a) + (← eval env b))
  | .mul a b => do pure ((← eval env a) * (← eval env b))
  | .neg a => do pure (- (← eval env a))
  | .letE x v b => do eval (env.insert x (← eval env v)) b

def simplify : Expr → Expr
  | .add (.num 0) e | .add e (.num 0) => simplify e
  | .mul (.num 1) e | .mul e (.num 1) => simplify e
  | .mul (.num 0) _ | .mul _ (.num 0) => .num 0
  | .add a b => .add (simplify a) (simplify b)
  | .mul a b => .mul (simplify a) (simplify b)
  | .neg (.neg e) => simplify e
  | .neg e => .neg (simplify e)
  | .letE x v b => .letE x (simplify v) (simplify b)
  | e => e

def showResult : Except String Int → String
  | .ok v => s!"ok {v}"
  | .error e => s!"error {e}"

def exprs : List Expr :=
  [ .add (.num 1) (.mul (.num 2) (.num 3)),
    .letE "x" (.num 5) (.mul (.var "x") (.add (.var "x") (.num 0))),
    .add (.var "y") (.num 1),
    .neg (.neg (.mul (.num 1) (.num 100000000000000000000))) ]

mutual
  def isEven : Nat → Bool
    | 0 => true
    | n + 1 => isOdd n
  def isOdd : Nat → Bool
    | 0 => false
    | n + 1 => isEven n
end

def wordCounts (words : List String) : List (String × Nat) :=
  let counts : TreeMap String Nat :=
    words.foldl (fun m w => m.insert w (m.getD w 0 + 1)) {}
  counts.toList

def counter : StateM Nat Nat := do
  for i in [0:10] do
    modify (· + i)
  let s ← get
  set (s * 2)
  return s

def sieve (n : Nat) : Array Nat := Id.run do
  let mut flags := Array.replicate (n + 1) true
  let mut primes := #[]
  for i in [2:n + 1] do
    if flags[i]! then
      primes := primes.push i
      let mut j := i * i
      while j ≤ n do
        flags := flags.set! j false
        j := j + i
  return primes

class Shape (α : Type) where
  area : α → Nat
  name : α → String

structure Sq where
  side : Nat

structure Rc where
  w : Nat
  h : Nat

instance : Shape Sq := ⟨fun s => s.side * s.side, fun _ => "square"⟩
instance : Shape Rc := ⟨fun r => r.w * r.h, fun _ => "rect"⟩

def describe [Shape α] (x : α) : String := s!"{Shape.name x} {Shape.area x}"

def hashes : HashMap Expr Nat :=
  exprs.foldl (fun m e => m.insert (simplify e) (m.size)) {}

def results : List String :=
  exprs.map (fun e => showResult (eval {} e)) ++
    exprs.map (fun e => showResult (eval {} (simplify e))) ++
    exprs.map (fun e => toString (repr (simplify e))) ++
    [ toString (isEven 1000), toString (isOdd 1000),
      toString (wordCounts ["b", "a", "b", "c", "a", "b"]),
      toString (counter.run 3),
      toString (sieve 100), toString (sieve 5000).size,
      describe (Sq.mk 4), describe (Rc.mk 3 5),
      toString hashes.size, toString (exprs.map (hashes.contains ·)),
      toString ((List.range 20).map (fun n => n.toFloat.sqrt)),
      toString ("the quick brown fox".splitOn " " |>.map String.capitalize),
      toString ((List.range 30).foldl (fun a n => a * (n + 1)) 1) ]
