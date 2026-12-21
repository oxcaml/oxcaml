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

/-! The initialisers of a module run in the order in which Lean compiled
their declarations, whether they are declared with `initialize`, with
`builtin_initialize` or with an attribute, and whatever the order in which a
macro elaborates the commands that it is given. -/

macro "later " a:command " after " b:command : command =>
  `($b:command $a:command)

initialize log : IO.Ref (Array String) ← IO.mkRef #[]

def note (s : String) : IO Unit := log.modify (·.push s)

initialize base : Nat ← do note "base"; pure 20

builtin_initialize note s!"a builtin action after base ({base})"

initialize twice : Nat ← do note s!"twice ({base})"; pure (2 * base)

@[init] def manual : IO Unit := note s!"an action with [init] ({twice})"

def makeCell : IO (IO.Ref Nat) := do note "cell"; IO.mkRef (twice + 2)

@[init makeCell] opaque cell : IO.Ref Nat

builtin_initialize counter : IO.Ref Nat ← do note "counter"; IO.mkRef 0

-- The macro elaborates the second command first.
later builtin_initialize do counter.modify (· * 2); note "doubled"
  after initialize do counter.set 21; note "set"

@[builtin_init] def builtinManual : IO Unit := do
  note s!"an action with [builtin_init] ({← counter.get})"

initialize note "last"

def main : IO Unit := do
  for line in ← log.get do IO.println line
  IO.println s!"{base} {twice} {← cell.get} {← counter.get}"
