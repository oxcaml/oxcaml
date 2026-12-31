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

/-! Hypotheses whose statements compute. Lean erases a proof without reducing
its statement. The interface of the module is generated in the same way: the
statement `Counted 12` reduces only by evaluating `count 12 0`, which exceeds
the default limit on the depth of recursion. The limit is raised for the
whole file because Lean itself reduces the statement where it elaborates the
structure and the applications. The exporter does not read this option. -/

set_option maxRecDepth 100000

def count : Nat → Nat → Nat
  | 0, acc => acc + 1
  | n + 1, acc => count n (count n acc)

def Counted (n : Nat) : Prop := if count n 0 = 0 then False else True

theorem count_ne_zero : ∀ n acc, count n acc ≠ 0
  | 0, _ => Nat.succ_ne_zero _
  | n + 1, acc => count_ne_zero n (count n acc)

/-- The proof does not evaluate `count 12 0`. It is a theorem and not an
axiom, because a module whose declarations depend on an axiom of the program
is rejected. -/
theorem counted : Counted 12 := by
  unfold Counted
  split
  · exact absurd ‹count 12 0 = 0› (count_ne_zero 12 0)
  · trivial

/-- The statement is the type of a parameter of a function. -/
def checked (n : Nat) (_ : Counted 12) : Nat := n

/-- The statement is the type of a parameter of a type. -/
structure Witnessed (h : Counted 12) where
  value : Nat
  name : String

def witnessed : Witnessed counted := ⟨4, "w"⟩

def Witnessed.total {h : Counted 12} (w : Witnessed h) : Nat :=
  w.value + w.name.length

def results : List String :=
  [toString (checked 3 counted), toString witnessed.total]
