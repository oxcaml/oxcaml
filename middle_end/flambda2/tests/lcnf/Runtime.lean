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

/-! Hashing, thunks, panics, tracing and other runtime helpers, and more
array operations. -/

/-- Returns its argument. Lean's compiler does not inline this function, so
it cannot compute at compile time a result that depends on a call of it. -/
@[noinline] def input {α : Type} (a : α) : α := a

def hashes : List String :=
  ["", "a", "abcdefgh", "abcdefghi", "héllo wörld, a longer string"].map
    (fun s => s!"{hash s} {s.hash} {mixHash (hash s) 42} \
      {hash (s, 1)} {hash [s, s]}") ++
  [toString (mixHash (input 0) 0),
   toString (mixHash (input 18446744073709551615) 1),
   toString (hash (input (42 : UInt32))), toString (hash (input 'x')),
   toString (hash (input (3 : UInt8))), toString (hash (input (some 5))),
   toString (hash (`foo.bar : Lean.Name)), toString (hash (-3 : Int)),
   toString (hash #[1, 2, 3])]

def lazyCount : Thunk Nat :=
  Thunk.mk fun _ => (List.range 1000).foldl (· + ·) 0

def thunks : List String :=
  [toString lazyCount.get, toString lazyCount.get,
   toString (Thunk.pure 5).get, toString ((lazyCount.map (· * 2)).get),
   toString ((Thunk.pure "a").bind fun s => Thunk.pure (s ++ "b")).get]

def panics : List String :=
  [toString (#[1, 2, 3][7]!), toString ("abc".get! ⟨10⟩),
   toString ((#[1, 2] : Array Nat).set! 5 0),
   toString (dbgTrace "tracing" fun _ => 17),
   toString (@panic Nat _ "a panic"),
   toString ([1, 2, 3][9]!)]

def names : List String :=
  [toString (`a.b == `a.b), toString (`a.b == `a.c),
   toString (Lean.Name.mkNum `a 3 == Lean.Name.mkNum `a 3),
   toString (Lean.Name.mkNum `a 3 == `a), toString (`x == Lean.Name.anonymous)]

def arrays : List String :=
  let a := #[10, 20, 30, 40, 50]
  [toString (a.swap 0 4), toString (a.swapIfInBounds 1 9), toString a,
   toString (a.extract 1 3), toString (a.insertIdx! 2 99), toString a.pop,
   toString (#[] : Array Nat).pop, toString (a.eraseIdx! 0),
   toString (Array.replicate 3 "x"), toString (a.modify 2 (· + 1)),
   toString (a.zip #["a", "b"]), toString (a.filter (· > 25)),
   toString (a.foldr (· :: ·) []), toString (a.toList.toArray),
   toString (a.reverse.qsort (· < ·)), toString a.usize,
   toString (a.mapIdx fun i x => i * x), toString (a.any (· == 30)),
   toString (a.all (· < 60)), toString (Array.range 6),
   toString ((List.range 2000).toArray.foldl (· + ·) 0),
   toString (a.binSearch 30 (· < ·)), toString (a.findIdx? (· == 40)),
   toString ((Array.emptyWithCapacity 8 : Array Nat).push 1)]

def misc : List String :=
  [toString System.Platform.numBits, toString System.Platform.isWindows,
   toString (strictAnd true false), toString (strictOr false true),
   toString (decide (USize.size > 0))]

def results : List String :=
  hashes ++ thunks ++ panics ++ names ++ arrays ++ misc
