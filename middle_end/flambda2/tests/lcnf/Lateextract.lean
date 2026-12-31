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

/-! A constant subterm that Lean moved out of a declaration is computed
once, also when a later `attribute` command marks the function that it
calls `[never_extract]`. The same subterm in a declaration that follows the
command is computed at each use. -/

@[noinline] def weigh (n : Nat) : Nat :=
  dbg_trace "weighing {n}"
  n + 1

@[noinline] def addBefore (n : Nat) : Nat := weigh 7 + n

attribute [never_extract] weigh

@[noinline] def addAfter (n : Nat) : Nat := weigh 7 + n

inductive Shape where
  | point
  | circle (radius : Nat)
  | line

@[noinline] def ofRadius (n : Nat) : Shape :=
  if n == 0 then .point else .circle n

@[noinline] def score (x : Nat) : Nat := x + (ofRadius 7).ctorIdx

attribute [never_extract] ofRadius

def main (args : List String) : IO Unit := do
  IO.println (addBefore args.length)
  IO.println (addBefore (args.length + 1))
  IO.println (addAfter args.length)
  IO.println (addAfter (args.length + 1))
  IO.println (score 42)
