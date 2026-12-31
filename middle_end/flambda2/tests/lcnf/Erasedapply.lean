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

/-! Applications of erased values. A type or a proof has no representation,
but polymorphic code may still apply one, and the result is then erased
too. -/

universe u v w

def natFamily (_ : Nat) : Type := Nat

def pairFamily (_ : Nat) (_ : String) : Type := Nat × String

/-- [f] may be erased. -/
@[noinline]
def applyBoth (α : Type) (β : Type 1) (f : α → β) (a : α) :
    α × β × (α → β) :=
  ⟨a, f a, f⟩

@[noinline]
def applyTwo {α : Type u} {β : Type v} {γ : Type w} (f : α → β → γ)
    (a : α) (b : β) (k : γ → Nat) : Nat :=
  k (f a b)

@[noinline]
def same {δ : Type u} (x : δ) : δ := x

/-- [applyTwo] passes two arguments to a function that takes one. It applies
the result, which is erased, to the second argument. -/
@[noinline]
def viaSame {β : Type} {γ : Type 1} (x : β → γ) (b : β) : Nat :=
  applyTwo same x b (fun _ => 7)

@[noinline]
def pick {δ : Type u} (xs : List δ) (n : Nat) : δ → δ :=
  if n == 0 then fun d => xs.headD d else fun d => d

@[noinline]
def viaPick {β : Type} {γ : Type 1} (x : β → γ) (b : β) (n : Nat) :
    Nat :=
  applyTwo (pick [x] n) x b (fun _ => 8)

@[noinline]
def partialThen {α β : Type} {γ : Type 1} (f : α → β → γ) (a : α) :
    β → γ :=
  f a

@[noinline]
def applyLater {β : Type} {γ : Type 1} (g : β → γ) (b : β)
    (k : γ → Nat) : Nat :=
  k (g b)

/-- Erased values stored in a list and applied when taken out. -/
@[noinline]
def applyAll {α : Type} {β : Type 1} (fs : List (α → β)) (a : α) : Nat :=
  (fs.map (· a)).length

def main : IO Unit := do
  IO.println (applyBoth Nat Type natFamily 42).1
  IO.println (applyTwo pairFamily 1 "x" (fun _ => 5))
  IO.println (viaSame natFamily 2)
  IO.println (viaPick natFamily 2 0)
  IO.println (viaPick natFamily 2 1)
  IO.println (applyLater (partialThen pairFamily 3) "y" (fun _ => 9))
  IO.println (applyAll [natFamily, natFamily] 3)
