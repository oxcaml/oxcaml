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

import Stackargs

/-! Prints the lines that `main.ml` prints. `main.expected` is the output of
the program that Lean's own compiler builds from this file, `Stackargs.lean`
and `stack_args.c`:

    lean -o Stackargs.olean -c Stackargs.c Stackargs.lean
    LEAN_PATH=. lean -c Reference.c Reference.lean
    leanc -O3 -o reference Stackargs.c Reference.c stack_args.c
    ./reference > main.expected

No rule builds this program. -/

def main : IO Unit := do
  let seed : UInt64 := 0x0123456789abcdef
  for case in [0:19] do
    let case := case.toUInt32
    IO.println s!"{case} {literal case} {computed case 0} {computed case seed}"
