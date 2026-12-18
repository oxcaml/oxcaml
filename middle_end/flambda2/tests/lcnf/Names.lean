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

/-- Returns its argument. Lean's compiler does not inline this function, so
it does not replace a use of a constant defined with it by the value of the
constant. -/
@[noinline] def input (n : Nat) : Nat := n

/-! Declarations whose names differ only in where their components end, or in
whether a component is a number or a string. -/

def Dotted.x : Nat := input 1

def «Dotted.x» : Nat := input 2

def Dotted.«x.y».z : Nat := input 3

def Dotted.x.«y.z» : Nat := input 4

def Dotted.«x.y.z» : Nat := input 5

def «back\slash» : Nat := input 6

def «back\».slash : Nat := input 7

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

/-! Declarations with the names that the compiler gives to declarations
derived from another: the boxed version of a function and a boxed scalar.
[Derived] and [Derived.scalar] are not declared. -/

@[noinline]
def Derived._boxed (n : Nat) : Nat := n + 30

@[noinline]
def Derived._boxed_const_1 (n : Nat) : Nat := n + 40

@[noinline]
def Derived.scalar._boxed (x : UInt64) : UInt64 := x + 50

def Derived._boxed_const_2 : UInt64 := 60

/-- A scalar that the compiler boxes, and the one declared above. -/
@[noinline]
def Derived.boxes (x : UInt64) : Option UInt64 :=
  if x == 0 then some 123456789012 else some Derived._boxed_const_2

/-! A declaration with the name that the exporter gives to a closed term
extracted from another declaration, here the text that [Derived.greet]
appends. -/

@[noinline]
def Derived.greet (name : String) : String := name ++ ", hello"

@[noinline]
def Derived.greet._once._closed_0 : String := "mine"

/-! Declarations whose names are OxCaml keywords, or would produce in the
interface a constructor name that is not an identifier, or a comment
containing what OxCaml reads as the start of a string. -/

def effect : Nat := input 8

def «layout_» : Nat := input 9

def «borrow_» : Nat := input 10

inductive Token where
  | tok (s : String)
  | x

inductive «_12» where
  | tok (s : String)
  | y

@[noinline]
def Token.text : Token → String
  | .tok s => s
  | .x => "x"

@[noinline]
def «_12».text : «_12» → String
  | .tok s => s
  | .y => "y"

def «{|» : Nat := input 11

def results : List String :=
  [toString Dotted.x, toString «Dotted.x», toString Dotted.«x.y».z,
   toString Dotted.x.«y.z», toString Dotted.«x.y.z»,
   toString «back\slash», toString «back\».slash,
   toString (Digits.«7» 1), toString («Digits.7» 1),
   toString (Twice.«f.g» (· + 1) 5), toString (Twice.f.g (· + 1) 5),
   describe .«round.flat», describe .square, describe' .round,
   describe' (.«flat.square» 3),
   toString (Derived._boxed 1), toString (Derived._boxed_const_1 1),
   toString ((List.range 2).map Derived._boxed),
   toString ([5].map Derived.scalar._boxed),
   toString (Derived.boxes 0), toString (Derived.boxes 1),
   Derived.greet "you", Derived.greet._once._closed_0,
   toString effect, toString «layout_», toString «borrow_»,
   Token.text (.tok "t"), «_12».text (.tok "12"), toString «{|»]
