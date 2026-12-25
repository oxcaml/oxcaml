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

/-! `String.length` of strings whose characters take one to four bytes, at
every position relative to the words in which the bytes are counted. -/

def characters : Array Char := #['a', 'é', '€', '😀', 'b', 'ß', '中', '𝔸', 'c']

/-- The first `count` characters of a string that repeats `characters` from
the given index. -/
@[noinline] def sample (count first : Nat) : String := Id.run do
  let mut result := ""
  for i in [0:count] do
    result := result.push characters[(first + i) % characters.size]!
  return result

def results : List String :=
  let lengths (first : Nat) :=
    (List.range 40).map fun count => (sample count first).length
  let long := sample 5000 0
  [toString (lengths 0), toString (lengths 1), toString (lengths 3),
    toString "".length, toString (long.length, long.utf8ByteSize),
    toString (long ++ "x").length, toString ("x" ++ long).length,
    toString (String.ofList (List.replicate 1000 '€')).length,
    toString (String.ofList (List.replicate 1001 'x')).length]
