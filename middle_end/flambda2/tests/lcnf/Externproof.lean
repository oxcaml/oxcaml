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

/-! An external function that takes a proof is defined by a Lean declaration
of the same module that is exported under its name and does not take the
proof. A proof is not passed to an external function. -/

@[extern "test_half_of_even"]
opaque halfEven (x : UInt32) (_ : x % 2 = 0) : UInt32

@[export test_half_of_even] def halfImpl (x : UInt32) : UInt32 := x / 2

@[extern "test_checked_sum"]
opaque checkedSum (x : UInt32) (_ : x % 2 = 0) (y : UInt32) : UInt32

@[export test_checked_sum]
def checkedSumImpl (x y : UInt32) : UInt32 := x + 2 * y

def main : IO Unit := do
  IO.println (halfEven 42 (by decide))
  IO.println (checkedSum 4 (by decide) 10)
