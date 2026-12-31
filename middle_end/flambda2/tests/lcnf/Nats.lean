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

/-! Natural numbers and integers, including values needing bignums. -/

/-- Returns its argument. Lean's compiler does not inline this function, so
it cannot compute at compile time a result that depends on a call of it. -/
@[noinline] def input {α : Type} (a : α) : α := a

def fact : Nat → Nat
  | 0 => 1
  | n + 1 => (n + 1) * fact n

def fib (n : Nat) : Nat := Id.run do
  let mut a := 0
  let mut b := 1
  for _ in [0:n] do
    (a, b) := (b, a + b)
  return a

def gcd' : Nat → Nat → Nat
  | 0, b => b
  | a + 1, b => gcd' (b % (a + 1)) (a + 1)
termination_by a => a
decreasing_by exact Nat.mod_lt _ (Nat.succ_pos _)

def collatz (n : Nat) (fuel : Nat) : Nat :=
  match fuel with
  | 0 => 0
  | fuel + 1 =>
    if n ≤ 1 then 0
    else if n % 2 == 0 then 1 + collatz (n / 2) fuel
    else 1 + collatz (3 * n + 1) fuel

def results : List String :=
  [ toString (fact 10), toString (fact 25), toString (fact 40),
    toString (fib 50), toString (fib 100), toString (fib 200),
    toString (gcd' 1071 462),
    toString (collatz 27 1000),
    toString (input 2 ^ 100), toString (input 2 ^ 100 - input 2 ^ 99),
    toString (input 2 ^ 64 / 3), toString (input 2 ^ 100 % 1000007),
    toString (input (5 : Int) - 8), toString (input (-7 : Int) / 2),
    toString (input (-7 : Int) % 2),
    toString (input (2 : Int) ^ 70 * -3),
    toString (input 10 - 20),
    toString (Nat.sub (input 5) 3), toString (input 7 == 7),
    toString (decide (input 3 < 2)),
    toString (fact 30 == fact 30), toString (decide (fact 30 < fact 31)),
    toString (Nat.land (input 0xff0f) 0x0ff0), toString (input 1 <<< 70),
    toString ((input 1 <<< 70) >>> 68) ]
