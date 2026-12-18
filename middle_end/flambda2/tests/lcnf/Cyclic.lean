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

import Cyclicdefs

/-! Constants that depend on themselves through a function, in this module
and in an imported one. -/

mutual

/-- Reads [origin], unless the argument is zero. -/
@[noinline] unsafe def path (n : Nat) : List Nat :=
  if n == 0 then [0] else n :: (origin ++ path (n - 1))

unsafe def origin : List Nat := 7 :: path 0

end

unsafe def main (args : List String) : IO Unit := do
  let n := args.length
  IO.println s!"{fromSeed (n + 5)} {seed} {doubledSeed}"
  IO.println s!"{stepper.step (n + 10)} {stepper.name}"
  IO.println s!"{scaled (n.toUInt64 + 3)} {factor}"
  IO.println s!"{halved (n.toFloat + 3)} {half}"
  IO.println s!"{path (n + 2)} {origin}"
