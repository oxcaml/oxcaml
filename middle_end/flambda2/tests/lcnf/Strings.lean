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

/-! Strings and characters. -/

/-- Returns its argument. Lean's compiler does not inline this function, so
it cannot compute at compile time a result that depends on a call of it. -/
@[noinline] def input {α : Type} (a : α) : α := a

def greet (name : String) : String := "Hello, " ++ name ++ "!"

def countChar (c : Char) (s : String) : Nat :=
  s.foldl (fun n c' => if c == c' then n + 1 else n) 0

def caesar (k : Nat) (s : String) : String :=
  s.map fun c =>
    if c.isLower then Char.ofNat ((c.toNat - 97 + k) % 26 + 97) else c

def results : List String :=
  let s := input "héllo wörld"
  [ greet "OxCaml",
    toString s.length, toString s.utf8ByteSize,
    toString (countChar 'l' s),
    caesar 3 "hello, world",
    s.toUpper,
    String.intercalate ", " ["a", "b", "c"],
    toString (decide ("abc" < "abd")), toString ("abc" == "abc"),
    toString ("a,b,,c".splitOn ","),
    toString "12345".toNat!, toString ("x".toNat?),
    String.ofList ['a', 'b', 'c'].reverse,
    toString ("abc".toList),
    ((s.drop 6).take 3).toString,
    toString (input 'x').toNat, repr "quote\"d" |> toString ]
