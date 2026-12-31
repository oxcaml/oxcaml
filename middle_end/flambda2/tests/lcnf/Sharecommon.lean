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

/-! Checks `ShareCommon.shareCommon`. The result is equal to the value. In
Lean, equal constructors, arrays, strings and numbers within it become a
single object. With OxCaml the function returns its argument, so nothing is
shared (see "Object identity" in `lean/doc/LEAN-SEMANTIC-DIFFERENCES.md`), and
the expected output is in `Sharecommon.stdout.expected`. Tasks, references,
promises and handles are kept unchanged, and their contents are not
examined. -/

unsafe def sameImpl {α : Type} (a b : α) : Bool := ptrEq a b

/-- Whether two values are the same object. -/
@[implemented_by sameImpl]
def same {α : Type} (_ _ : α) : Bool := false

@[noinline] def share {α : Type} (a : α) : α := ShareCommon.shareCommon a

/-- A string that is a separate object. Lean does not share equal strings
whose capacities differ, as do those of a literal and of a string created
here. All the strings in this test are therefore created here. -/
@[noinline] def fresh (s : String) : BaseIO String :=
  return String.ofList s.toList

structure Mixed where
  name : String
  data : Array Nat
  byte : UInt8
  flag : Bool
  float : Float
  word : UInt64
  big : Nat
  deriving BEq

@[noinline] def mixed (byte : UInt8) (float : Float) (word : UInt64) :
    BaseIO Mixed :=
  return { name := ← fresh "s", data := #[1, 2].push 3, byte, flag := true,
           float, word, big := 2 ^ 80 + word.toNat }

@[noinline] def big (n : Nat) : BaseIO Nat :=
  return 2 ^ 100 + n

@[noinline] def strings (n : Nat) : BaseIO (List (Nat × String)) :=
  (List.range n).mapM fun i => return (i % 5, ← fresh "element")

/-- Shares two values together and prints whether they were the same object
before, and whether they are afterwards. -/
def pair {α : Type} [BEq α] (what : String) (make₁ make₂ : BaseIO α) :
    IO Unit := do
  let a ← make₁
  let b ← make₂
  let (a', b') := share (a, b)
  IO.println s!"{what}: equal {a == a' && b == b'}, \
    same {same a b} then {same a' b'}"

def main : IO Unit := do
  IO.println s!"scalars: {share (5 : Nat)} {share 'c'} {share true}"
  pair "equal strings" (fresh "abc") (fresh "abc")
  pair "different strings" (fresh "abc") (fresh "abd")
  pair "big numbers" (big 1) (big 1)
  pair "different big numbers" (big 1) (big 2)
  let negative : BaseIO Int := return -(← big 1)
  pair "negative big numbers" negative negative
  pair "options" (some <$> fresh "x") (some <$> fresh "x")
  pair "structures" (mixed 1 2.5 (2 ^ 63 + 1)) (mixed 1 2.5 (2 ^ 63 + 1))
  pair "structures, another byte"
    (mixed 1 2.5 (2 ^ 63 + 1)) (mixed 2 2.5 (2 ^ 63 + 1))
  pair "structures, another word" (mixed 1 2.5 (2 ^ 63 + 1)) (mixed 1 2.5 1)
  pair "structures, another zero" (mixed 1 0.0 7) (mixed 1 (-0.0) 7)
  let array : BaseIO (Array String) :=
    return #[← fresh "a", ← fresh "b", ← fresh "c"]
  pair "arrays" array (return #[← fresh "a", ← fresh "b"].push (← fresh "c"))
  pair "arrays of different sizes" array (return (← array).pop)
  pair "empty arrays" (return (#[1] : Array Nat).pop) (return #[])
  pair "nested arrays"
    (return #[← array, #[← fresh "d"]].push #[])
    (return #[← array, #[← fresh "d"], #[]])
  pair "byte arrays"
    (return (← fresh "bytes").toUTF8)
    (return (← fresh "byte").toUTF8.push 115)
  pair "different byte arrays"
    (return (← fresh "bytes").toUTF8) (return (← fresh "byteS").toUTF8)
  pair "float arrays"
    (return FloatArray.mk #[1.5, 2.5]) (return (FloatArray.mk #[1.5]).push 2.5)
  pair "different float arrays"
    (return FloatArray.mk #[0.0]) (return FloatArray.mk #[-0.0])
  pair "long lists" (strings 200000) (strings 200000)
  -- Subterms, and values that differ only in their constructor.
  let (ok, error, list) :=
    share ((.ok (← fresh "abc") : Except String String),
           (.error (← fresh "abc") : Except String String),
           [← fresh "abc", ← fresh "abd", ← fresh "abc"])
  match ok, error, list with
  | .ok a, .error b, [c, d, e] =>
    IO.println s!"subterms: {same a b} {same a c} {same c d} {same c e} \
      {same ok error} {a} {b} {list}"
  | _, _, _ => IO.println "subterms: not as built"
  let elements := share (← strings 1000)
  IO.println s!"elements: {same elements[0]! elements[5]!} \
    {same elements[0]! elements[1]!} {same elements[3]!.2 elements[999]!.2}"
  -- An array that was updated, and whose older version is still used.
  let old := #[← fresh "p", ← fresh "q", ← fresh "p"]
  let new := old.set! 1 (← fresh "p")
  let (old', new') := share (old, new)
  IO.println s!"versions: {old'} {new'} {old} {new} {same old'[0]! new'[1]!}"
  IO.println s!"updates: {old'.push "t"} {new'.set! 1 "u"} {old'} {new'} {old}"
  let (twice, again) := share (← array, ← array)
  IO.println s!"one array: {same twice again} {twice.push "x"} {again} {twice}"
  -- Values that are kept unchanged and whose contents are not examined.
  let value ← fresh "t"
  let task ← IO.asTask (return (← fresh "t", ← fresh "t"))
  discard <| IO.wait task
  let (task', value) := share (task, value)
  match task'.get with
  | .ok (x, y) =>
    IO.println s!"task: {same task task'} {same x y} {same x value} {x}"
  | .error e => IO.println s!"task: {e}"
  let ref ← IO.mkRef (← fresh "r", ← fresh "r")
  let (ref', value) := share (ref, ← fresh "r")
  let (x, y) ← ref'.get
  IO.println s!"reference: {same ref ref'} {same x y} {same x value} {x}"
  let promise : IO.Promise String ← IO.Promise.new
  let (promise', result) := share (promise, promise.result?)
  promise'.resolve (← fresh "kept")
  IO.println s!"promise: {same promise promise'} {result.get} \
    {promise.result?.get}"
  -- A handle is kept unchanged, and the pairs are not shared with the objects
  -- that represent its state, which a read changes.
  IO.FS.writeFile "sharecommon_test.txt" "abc"
  let handle ← IO.FS.Handle.mk "sharecommon_test.txt" .read
  let pairs := (Array.range 64).map fun i => (0, i)
  let (handle', pairs) := share (handle, pairs)
  let bytes ← handle'.read 32
  IO.println s!"handle: {same handle handle'} {bytes.size} \
    {pairs.all fun pair => pair.1 == 0}"
  IO.FS.removeFile "sharecommon_test.txt"
