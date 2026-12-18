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

/-! Integers, including values needing bignums. -/

def i1 : Int := -123456789012345678901234567890123456789
def i2 : Int := 2 ^ 150 + 7
def minI : Int := -(2 ^ 62)

def sign (i : Int) : Int := match i with
  | .ofNat 0 => 0
  | .ofNat _ => 1
  | .negSucc _ => -1

/-- The tag of the object that represents `x`. For an immediate, the tag is
the immediate itself, as a 32-bit number. -/
@[noinline] unsafe def intTagImpl (x : Int) : Nat := getObjTagNat x
@[implemented_by intTagImpl] opaque intTag (x : Int) : Nat
@[noinline] unsafe def natTagImpl (x : Nat) : Nat := getObjTagNat x
@[implemented_by natTagImpl] opaque natTag (x : Nat) : Nat

def results : List String :=
  [ toString i1, toString (i1 + i2), toString (i1 - i2), toString (i1 * i2),
    toString (i1 * i1), toString (-i1), toString (-minI), toString (-(-minI)),
    toString (minI - 1), toString (minI - 1 + 1), toString (minI * -1),
    toString (i1.tdiv i2), toString (i1.tmod i2), toString (i2.tdiv i1),
    toString (i1 / i2), toString (i1 % i2), toString (i1 / -i2),
    toString (i1 % -i2),
    toString ((-7 : Int).tdiv 2), toString ((-7 : Int).tmod 2),
    toString ((-7 : Int) / 2), toString ((-7 : Int) % 2),
    toString ((7 : Int) / -2), toString ((7 : Int) % -2),
    toString ((-7 : Int) / -2), toString ((-7 : Int) % -2),
    toString (Int.fdiv (-7) 2), toString (Int.fmod (-7) 2),
    toString (Int.fdiv i1 1000), toString (Int.fmod i1 1000),
    toString (Int.bdiv i1 1000), toString (Int.bmod i1 1000),
    toString (i1 / 0), toString (i1 % 0), toString (minI / -1),
    toString (minI % -1),
    toString (i1.natAbs), toString (minI.natAbs), toString (i1.toNat),
    toString (i2.toNat),
    toString (Int.negSucc (2 ^ 70)), toString (Int.negSucc 5),
    toString (sign i1), toString (sign i2), toString (sign 0),
    toString (sign minI),
    toString (i1 == i1 + 0), toString (i1 == i2), toString (decide (i1 < i2)),
    toString (decide (i2 ≤ i1)), toString (decide (minI < minI + 1)),
    toString (decide (0 ≤ i1)), toString (decide (0 ≤ i2)),
    toString (i1 >>> 10), toString (i1.toInt8), toString (i1.toInt16),
    toString (i1.toInt32),
    toString (i1.toInt64), toString (i1.toISize), toString (i2.toInt64),
    toString (Int64.toInt (Int64.ofInt (-9223372036854775808))),
    toString (Int64.toInt 9223372036854775807),
    toString (Int8.toInt (Int8.ofInt (-128))),
    toString (Int16.toInt (Int16.ofInt (-32768))),
    toString (Int32.toInt (Int32.ofInt (-5))),
    toString (ISize.toInt (ISize.ofInt (-9223372036854775807))),
    toString (Int.trailingZeros (i1 * 2 ^ 77)),
    toString ((i1 * i2) / i2 == i1), toString (Int.gcd i1 i2),
    toString (Int.lcm (-12) 18),
    toString ((-3 : Int) ^ 41), toString (Int.toNat? (-3)).isNone,
    toString ((Int.toNat? 3).getD 0), toString (Int.emod (-2 ^ 100) 7),
    toString (Int.ediv (-2 ^ 100) (-7)),
    toString (intTag (-1)), toString (intTag (-1)).toUInt64,
    toString (intTag (-5)), toString (intTag 7), toString (natTag (2 ^ 40 + 3)),
    toString (natTag (2 ^ 62 - 1)) ]
