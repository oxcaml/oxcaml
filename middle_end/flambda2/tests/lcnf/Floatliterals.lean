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

/-! Floating-point literals of many forms, compared by their bits. The
compiler emits them as constants, which must equal the numbers computed by
Lean's library. Some of them, in [scientific], are also computed at run time
from a mantissa and an exponent that the compiler does not know. -/

def doubles : List Float :=
  [0.0, -0.0, 1.0, -1.0, 0.1, 0.25, 0.5, 65536.0, 1.5e3, -2.5e-3,
   0.30000000000000004, 3.141592653589793238462643383279, 1e22, 1e23,
   9007199254740992.0, 9007199254740993.0, 9007199254740995.0,
   123456789012345678901234567890.0, 0.000000000000000000000000000001,
   1.7976931348623157e308, 1.7976931348623158e308, 1.7976931348623159e308,
   1.8e308, 1e400, 2.2250738585072014e-308, 2.2250738585072011e-308,
   2.2250738585072009e-308, 1e-310, 1e-320, 4.9e-324, 5e-324, 3e-324,
   2.4703282292062327e-324, 2.4703282292062328e-324, 2e-324, 1e-400,
   6.02214076e23, 1.602176634e-19, 4503599627370496.5, 4503599627370497.5,
   0.1e1, 100e-2, 0.000001e6, 8.5e0, 17976931348623157e292]

def singles : List Float32 :=
  [0.0, -0.0, 1.0, -1.0, 0.1, 0.25, 65536.0, -2.5e-3, 16777216.0,
   16777217.0, 16777219.0, 3.4028235e38, 3.4028236e38, 3.5e38, 1e39,
   1.17549435e-38, 1.17549421e-38, 1e-40, 1.4e-45, 1e-45, 7e-46, 1e-46,
   0.30000001192092896, 3.141592653589793238462643383279, 1e10, 1e11,
   8388608.5, 8388609.5, 123456789012345678901234567890.0]

/-- Literals at their point of use rather than in a list. -/
@[noinline] def scaled (x : Float) : Float := x * 0.1 + 1e-7 - 2.5e10

@[noinline] def pick (b : Bool) : Float := if b then -1.5e3 else 2.5e-3

@[noinline] def pick32 (b : Bool) : Float32 := if b then -1.5e3 else 2.5e-3

@[noinline] def fromNumbers (x : Float) : List Float :=
  [x + 2, x + (7 : Float), x - 3, Float.ofInt (-7) * x, Float.ofNat 12 / x,
   x + (18446744073709551617 : Float), -(5 : Float) + x]

@[noinline] def fromNumbers32 (x : Float32) : List Float32 :=
  [x + 2, x - 3, Float32.ofInt (-7) * x, Float32.ofNat 12 / x,
   x + (16777217 : Float32), (0.1 : Float).toFloat32 + x,
   Float32.ofBits 0x7f7fffff - x]

@[noinline] def conversions (x : Float) : List Float :=
  [x + Float.ofBits 0x3ff8000000000000, x + (0.1 : Float32).toFloat]

/-- Numbers given as the mantissa and exponent that Lean produces when reading
them. The compiler cannot know these values here. -/
def scientific : List (Nat × Bool × Nat) :=
  [(0, false, 0), (1, true, 1), (25, true, 2), (15, false, 2), (1, false, 22),
   (1, false, 23), (9007199254740993, false, 0),
   (123456789012345678901234567890, false, 0), (1, true, 30),
   (17976931348623157, false, 292), (17976931348623159, false, 292),
   (18, false, 307), (1, false, 400), (22250738585072014, true, 324),
   (22250738585072011, true, 324), (49, true, 325), (5, true, 324),
   (24703282292062327, true, 340), (24703282292062328, true, 340),
   (1, true, 400), (3141592653589793238462643383279, true, 30),
   (34028235, false, 31), (34028236, false, 31), (14, true, 46),
   (7, true, 46), (16777217, false, 0), (83886085, true, 1)]

@[noinline] def computed (entry : Nat × Bool × Nat) : Float × Float32 :=
  (Float.ofScientific entry.1 entry.2.1 entry.2.2,
   Float32.ofScientific entry.1 entry.2.1 entry.2.2)

def results : List String :=
  doubles.map (toString ·.toBits)
    ++ singles.map (toString ·.toBits)
    ++ [scaled 3, pick true, pick false].map (toString ·.toBits)
    ++ [pick32 true, pick32 false].map (toString ·.toBits)
    ++ (fromNumbers 1.5).map (toString ·.toBits)
    ++ (fromNumbers32 1.5).map (toString ·.toBits)
    ++ (conversions 1.5).map (toString ·.toBits)
    ++ scientific.map fun entry =>
      let (double, single) := computed entry
      s!"{double.toBits} {single.toBits}"
