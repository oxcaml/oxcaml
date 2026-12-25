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

/-! Natural numbers needing bignums, through the Lean runtime's primitives. -/

/-- Returns its argument. Lean's compiler does not inline this function, so
it cannot compute at compile time a result that depends on a call of it. -/
@[noinline] def input {α : Type} (a : α) : α := a

def big1 : Nat := input 123456789012345678901234567890123456789
def big2 : Nat := input 2 ^ 200 - 12345
/-- The smallest number that is not an immediate value in OxCaml. -/
def big3 : Nat := input 2 ^ 62

def fact : Nat → Nat
  | 0 => 1
  | n + 1 => (n + 1) * fact n

def sumDigits (n : Nat) : Nat := (Nat.toDigits 10 n).foldl
  (fun acc c => acc + (c.toNat - '0'.toNat)) 0

def collatzMax (n : Nat) : Nat → Nat
  | 0 => n
  | fuel + 1 => if n ≤ 1 then n else
      let m := if n % 2 == 0 then n / 2 else 3 * n + 1
      max n (collatzMax m fuel)

def results : List String :=
  [ toString big1, toString (big1 + big2), toString (big2 - big1),
    toString (big1 - big2), toString (big1 * big2), toString (big2 / big1),
    toString (big2 % big1), toString (big2 / 7), toString (big2 % 7),
    toString (big1 / 0), toString (big1 % input 0), toString (big3 - 1),
    toString (big3 + input 0), toString (big3 - input 2 ^ 62),
    toString (big3 * big3),
    toString (Nat.gcd (fact 30) (input 2 ^ 100)), toString (Nat.gcd big1 big2),
    toString (Nat.log2 big2), toString (Nat.log2 big3),
    toString (Nat.log2 (input 0)),
    toString (big1 &&& big2), toString (big1 ||| big2),
    toString (big1 ^^^ big2),
    toString (big2 &&& big3), toString (big3 &&& (big3 - 1)),
    toString (big2 &&& 0xff), toString (input 0xff &&& big1),
    toString (big3 ||| (big3 - 1)), toString (big2 ||| big3),
    toString (input 5 ||| big1), toString (big3 ||| input 0),
    toString (big2 ^^^ (input 2 ^ 200 - 12345)),
    toString (big3 ^^^ (big3 - 1)),
    toString (big1 ^^^ 1), toString (input 1 ^^^ big3),
    toString (big1 <<< 100), toString ((big3 - 1) <<< 1),
    toString (big3 <<< input 0), toString (big2 <<< 64),
    toString (input 0 <<< 200), toString (input 1 <<< 61),
    toString (input 1 <<< 62), toString (input 1 <<< 63),
    toString (input 3 <<< 64),
    toString (big1 >>> 50), toString (big2 >>> 300), toString (big3 >>> 62),
    toString (big2 >>> input 0), toString (big2 >>> 137),
    toString (big1 == big1 + input 0), toString (big1 == big2),
    toString (decide (big1 < big2)), toString (decide (big2 ≤ big1)),
    toString (decide (5 < big3)), toString (decide (big3 ≤ 5)),
    toString (Nat.pred big3), toString (Nat.succ (big3 - 1)),
    toString (fact 50), toString (sumDigits (fact 100)),
    toString (Nat.repr (input 2 ^ 64)),
    String.join ((Nat.toDigits 16 (input 2 ^ 70 + 255)).map Char.toString),
    toString (input 3 ^ 200 % (10 ^ 9 + 7)),
    toString (Nat.powMod (input 3) (2 ^ 70) 1000003),
    toString (big2.toUInt8), toString (big2.toUInt16), toString (big2.toUInt32),
    toString (big2.toUInt64), toString (big2.toUSize),
    toString (big1.toUInt64.toNat),
    toString (input 18446744073709551615).toUInt64.toNat,
    toString (input 18446744073709551615).toUSize.toNat,
    toString ((input 18446744073709551615).toUInt64.toNat + 1),
    toString (collatzMax 77031 400),
    toString (Nat.trailingZeros (fact 40)), toString (Nat.trailingZeros big3),
    toString (hash big2), toString (hash (input 12345)),
    toString (big2.toInt8), toString (big2.toInt16), toString (big2.toInt32),
    toString (big2.toInt64), toString (big2.toISize), toString (big3.toInt64),
    toString (input 2 ^ 63 - 1).toUInt64,
    toString (input 2 ^ 4000 / input 3 ^ 2000) ]
