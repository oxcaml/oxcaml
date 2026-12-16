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

inductive Tree where
  | leaf : Tree
  | node : Tree → Nat → Tree → Tree

def Tree.sum : Tree → Nat
  | .leaf => 0
  | .node l v r => l.sum + v + r.sum

def Tree.insert (t : Tree) (x : Nat) : Tree :=
  match t with
  | .leaf => .node .leaf x .leaf
  | .node l v r =>
    if x < v then .node (l.insert x) v r else .node l v (r.insert x)

def Tree.toList : Tree → List Nat
  | .leaf => []
  | .node l v r => l.toList ++ v :: r.toList

def fromList (xs : List Nat) : Tree := xs.foldl Tree.insert .leaf

def addAll (xs : List Nat) (k : Nat) : List Nat := xs.map (· + k)

def twice (f : Nat → Nat) (x : Nat) : Nat := f (f x)

def useTwice (n : Nat) : Nat := twice (fun x => x + n) 10

def adder (n : Nat) : Nat → Nat := fun x => x + n

def answer : Nat := (fromList [30, 10, 2]).sum

structure P where
  a : UInt8
  b : Float
  c : Nat

def P.f (p : P) : Float := p.b + p.a.toFloat

def mkP (a : UInt8) (b : Float) (c : Nat) : P := { a, b, c }


def greeting : String := "hello from Lean"

def nextIO (n : Nat) : BaseIO Nat := pure (n + 1)

def twiceIO (n : Nat) : BaseIO Nat := do
  let m ← nextIO n
  nextIO m
