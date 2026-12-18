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

/-! Closed terms, which are computed on first use and then kept, used by
several tasks at once. Every task must see the same values, and changes that
one task makes to such a value must not be visible in another. -/

/-- A number that takes some time to compute. -/
@[noinline] def triangle (n : Nat) : Nat := (List.range n).foldl (· + ·) 0

@[noinline] def table (n : Nat) : Array Nat := (Array.range n).map (· * 3)

/-- Each use of an array below pushes onto it, which Lean does in place when
nothing else refers to the array. The kept array must not change. -/
@[noinline] def pushed (t : Nat) : Array Nat :=
  (#[10, 20, 30] : Array Nat).push t

@[noinline] def pushedTable (t : Nat) : Array Nat := (table 50).push t

@[noinline] def bytes (t : Nat) : ByteArray :=
  (ByteArray.mk #[1, 2, 3, 4]).push t.toUInt8

@[noinline] def floats (t : Nat) : FloatArray :=
  (FloatArray.mk #[0.5, 1.5, 2.5]).push t.toFloat

@[noinline] def big : Nat := 123456789012345678901234567890123456789

@[noinline] def root (x : Float) : Float := x + Float.sqrt 2.0

@[noinline] def name (t : Nat) : String :=
  String.join ["closed", " ", "term"] ++ toString t

@[noinline] def pairs : List (Nat × String) := [(1, "one"), (2, "two")]

@[noinline] def lookup (t : Nat) : Option String :=
  (pairs.find? (·.1 == t % 3)).map (·.2)

/- The closed term `odds 1` is computed by the functions that use it. -/
mutual
partial def evens (n : Nat) : Nat := if n == 0 then 0 else odds 1 + n
partial def odds (n : Nat) : Nat := if n == 0 then 1 else evens (n - 1) + 2
end

/-- The work of one task. [t] is the number of the task. -/
@[noinline] def work (t : Nat) : String := Id.run do
  let mut sum := 0
  for i in [0:200] do
    sum := sum + triangle 1000 + (pushed (t + i)).size
      + (pushedTable i)[50]! + (bytes i).size + (floats i).size
      + big % 1000 + (table 50)[49]!
  let a := pushed t
  let b := pushedTable t
  s!"{sum} {a} {b.size} {b[49]!} {b[50]!} {(bytes t).data} \
    {(floats t).data} {(root 1.0).toBits} {name t} {lookup t} {big + t} \
    {evens (t + 4)}"

def main : IO Unit := do
  -- Spawned once the program has started, when tasks run in parallel.
  let tasks := (List.range 16).map fun t => Task.spawn fun _ => work t
  for line in tasks.map Task.get do IO.println line
  -- The same again, now that every closed term has been computed.
  for line in (List.range 4).map work do IO.println line
  IO.println s!"{pushed 7} {(table 50).size} {triangle 1000}"
