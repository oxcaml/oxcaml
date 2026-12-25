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

/-! Initialisers declared with the attribute `[init]` run in the order of
their declarations, among those declared with `initialize`. -/

initialize log : IO.Ref (Array String) ← IO.mkRef #[]

def note (s : String) : IO Unit := log.modify (·.push s)

initialize base : Nat ← do note "base"; pure 20

@[init] def manual : IO Unit := note s!"an action with [init] ({base})"

def makeCell : IO (IO.Ref Nat) := do note "cell"; IO.mkRef (base + 2)

@[init makeCell] opaque cell : IO.Ref Nat

initialize note "between"

@[init] def second : IO Unit := do
  cell.modify (· * 2)
  note s!"a second action with [init] ({← cell.get})"

initialize total : Nat ← do note "total"; pure ((← cell.get) + base)

def main : IO Unit := do
  for line in ← log.get do IO.println line
  IO.println s!"{base} {← cell.get} {total}"
