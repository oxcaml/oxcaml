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

/-! Declarations whose names differ only in where their components end, or in
whether a component is a number or a string. -/

def Dotted.x : Nat := 1

def «Dotted.x» : Nat := 2

def Dotted.«x.y».z : Nat := 3

def Dotted.x.«y.z» : Nat := 4

def Dotted.«x.y.z» : Nat := 5

def «back\slash» : Nat := 6

def «back\».slash : Nat := 7

@[noinline]
def Digits.«7» (n : Nat) : Nat := n + 10

@[noinline]
def «Digits.7» (n : Nat) : Nat := n + 20

@[noinline]
def Twice.«f.g» (f : Nat → Nat) (n : Nat) : Nat := f (f n)

@[noinline]
def Twice.f.g (f : Nat → Nat) (n : Nat) : Nat := f n + 100

inductive «Shape.Kind» where
  | «round.flat» | square
  deriving Repr

inductive Shape.Kind where
  | round | «flat.square» (side : Nat)
  deriving Repr

def describe : «Shape.Kind» → String
  | .«round.flat» => "round and flat"
  | .square => "square"

def describe' : Shape.Kind → String
  | .round => "round"
  | .«flat.square» side => s!"flat square of side {side}"

def results : List String :=
  [toString Dotted.x, toString «Dotted.x», toString Dotted.«x.y».z,
   toString Dotted.x.«y.z», toString Dotted.«x.y.z»,
   toString «back\slash», toString «back\».slash,
   toString (Digits.«7» 1), toString («Digits.7» 1),
   toString (Twice.«f.g» (· + 1) 5), toString (Twice.f.g (· + 1) 5),
   describe .«round.flat», describe .square, describe' .round,
   describe' (.«flat.square» 3)]
