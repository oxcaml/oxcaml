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

/-! Declarations that compute a constructor index and call functions that
Lean's compiler must not merge (`never_extract`). The exporter reruns these
declarations under fresh names (see lean/tools/LcnfExport/Rerun.lean), and
the rerun must find the attribute for a name exactly where Lean found it:
Lean's test also holds for a name of the compiler, such as that of a
specialisation, of which a prefix has the attribute. Otherwise the rerun
does not give the code that Lean stored, and the declaration is rejected. -/

inductive Shape where
  | point
  | circle (r : Nat)
  | rect (w h : Nat)
  | empty

/-- Two calls of `panic` with the same message on one path. Lean specialises
`panic` for the declaration, and keeps the two calls, because the
specialisation has the attribute of `panic`. -/
def check (s : Shape) (n : Nat) : Nat :=
  if n > 100 then (panic "too big" : Nat) + (panic "too big" : Nat)
  else s.ctorIdx + n

/-- `Log` has the attribute. `Log.size` has not, although the name of `Log`
is a prefix of its name, and Lean merges its two calls in `user`: they differ
only in a type argument, which the mono phase erases. -/
@[never_extract, noinline] def Log (n : Nat) : Nat := n + 1

@[noinline] def Log.size (_α : Type) (n : Nat) : Nat := n * 2

def user (s : Shape) (n : Nat) : Nat :=
  Log.size Nat n + Log.size String n + s.ctorIdx

def main : IO Unit := do
  IO.println (check (.rect 1 2) 3)
  IO.println (check (.rect 1 2) 300)
  IO.println (user (.rect 1 2) 3 + Log 1)
