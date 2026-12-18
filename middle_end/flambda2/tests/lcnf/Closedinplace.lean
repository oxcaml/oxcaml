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

/-! Constant subterms that Lean's compiler leaves in place are computed at
each use, and those that it moves out are computed when they are first
used. -/

unsafe def tickImpl (n : Nat) : Nat :=
  unsafeBaseIO do
    let _ ← (IO.eprintln s!"tick {n}").toBaseIO
    pure (n + 1)

/-- A function with a visible effect, so that the number of times that a call
to it is evaluated, and when, is visible in the output. -/
@[implemented_by tickImpl, noinline]
def tick (n : Nat) : Nat := n + 1

/-- The call of [tick] is moved out, so it is evaluated once. -/
@[noinline] def once (n : Nat) : Nat :=
  tick 10 + n

set_option compiler.extract_closed false in
/-- The call of [tick] is left in place, as the option requires. -/
@[noinline] def each (n : Nat) : Nat :=
  tick 20 + n

set_option compiler.extract_closed false in
/-- The same for an array literal and the strings in it. -/
@[noinline] def words (n : Nat) : Array String :=
  #["one", "two", toString (tick 30)].push (toString n)

mutual
  /-- Lean leaves in place a constant call of a function that is compiled
  together with the caller, as [descend 1] is here. -/
  @[noinline] partial def ascend (n : Nat) : Nat :=
    if n < 2 then descend 1 + n else descend n

  @[noinline] partial def descend (n : Nat) : Nat :=
    if n < 3 then tick (40 + n) else ascend (n - 3)
end

@[noinline] def checked (n : Nat) : Nat :=
  if n > 5 then panic! s!"checked {n}" else n

/-- The constant subterms of a function are computed when they are first
used: [unused] is never computed, and [sum] is computed after "middle". -/
@[noinline] def lazily (args : List String) : IO Unit := do
  let unused := checked 100
  let sum := checked 10 + checked 20
  IO.eprintln "middle"
  if !args.isEmpty then IO.eprintln s!"unused {unused}"
  IO.eprintln s!"sum {sum}"
  IO.eprintln s!"sum {sum}"

/-- The arguments of the calls are not constants. A constant subterm of
[main] itself is computed where it stands (see Mainclosed.lean). -/
def main (args : List String) : IO Unit := do
  let n := args.length
  IO.eprintln s!"once {once n} {once (n + 1)}"
  IO.eprintln s!"each {each n} {each (n + 1)}"
  IO.eprintln s!"words {words n} {words (n + 1)}"
  IO.eprintln s!"ascend {ascend n} {ascend (n + 1)}"
  lazily args
