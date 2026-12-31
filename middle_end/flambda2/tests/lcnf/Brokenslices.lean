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

/-! `String.Slice.toNat?` of slices whose positions break the invariants of
`String.Slice`: positions beyond the end of the string, in the wrong order,
or too large for a machine word. The function reads the digits up to the end
of the string. -/

structure Positions where
  string : String
  start : Nat
  stop : Nat

/-- The slice of `string` from `start` to `stop`, whatever the positions.
The cast goes through `NonScalar`, since OxCaml rejects a cast between two
structures. -/
unsafe def sliceUnsafe (string : String) (start stop : Nat) : String.Slice :=
  unsafeCast (unsafeCast (Positions.mk string start stop) : NonScalar)

@[implemented_by sliceUnsafe]
def slice (string : String) (_start _stop : Nat) : String.Slice :=
  string.toSlice

def cases : List (String × Nat × Nat) :=
  [("123", 0, 3), ("123", 0, 4), ("123", 0, 100), ("123", 3, 100),
    ("123", 4, 100), ("123", 100, 200), ("123", 2, 1), ("12_", 0, 100),
    ("1_2", 0, 100), ("x12", 1, 100), ("", 0, 1), ("", 5, 9),
    ("123", 0, 2 ^ 62), ("123", 1, 2 ^ 63), ("123", 0, 2 ^ 64),
    ("123", 2 ^ 64, 2 ^ 64 + 2), ("123", 2 ^ 64, 0),
    ("12345678901234567890", 0, 100), ("12345678901234567890", 5, 2 ^ 64)]

def results : List String :=
  cases.map fun (string, start, stop) =>
    s!"{string.quote} [{start}, {stop}): {(slice string start stop).toNat?}"
