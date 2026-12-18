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

/-! Initialisers declared on a single line, and by a single macro (see
Initorder.lean). -/

initialize log : IO.Ref (List String) ← IO.mkRef []

initialize log.modify ("a" :: ·) initialize log.modify ("b" :: ·) initialize log.modify ("c" :: ·) initialize log.modify ("d" :: ·) initialize log.modify ("e" :: ·)

/-- Declares a counter, sets it and logs its value. -/
syntax "declare_counter " ident term:max : command

macro_rules
  | `(declare_counter $x $v) =>
    `(initialize $x:ident : IO.Ref Nat ← IO.mkRef 0
      initialize ($x : IO.Ref Nat).set $v
      initialize do log.modify (s!"set to {← ($x : IO.Ref Nat).get}" :: ·))

declare_counter first 1
declare_counter second 2 declare_counter third 3

/-! A closed term of an initialiser is computed where it is used, like that of
any other declaration. The same applies to a constant scalar that the
initialiser boxes. Neither is computed here, because the condition is
false. -/

unsafe def tickImpl (n : Nat) : Nat :=
  unsafeBaseIO do
    let _ ← (IO.println s!"tick {n}").toBaseIO
    pure (n + 1)

@[implemented_by tickImpl, noinline]
def tick (n : Nat) : Nat := n + 1

initialize guarded : Nat ← do
  if (← IO.getEnv "LEAN_TEST_VARIABLE_THAT_IS_NOT_SET").isSome then
    pure (tick 5)
  else pure 0

initialize guardedBox : Option UInt64 ← do
  if (← IO.getEnv "LEAN_TEST_VARIABLE_THAT_IS_NOT_SET").isSome then
    pure (some (UInt64.ofNat (tick 7)))
  else pure none
