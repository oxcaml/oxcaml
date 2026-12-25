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
import Lean.Util.ShareCommon

/-! Checks `ShareCommon` with a state (`ShareCommonM`, `withShareCommon` and
`ShareCommon.State.shareCommon`). In Lean, equal constructors, arrays, strings
and numbers become a single object, also when they belong to values that are
shared by different calls with the same state. With OxCaml the value and the
state are returned unchanged, so nothing is shared (see "Object identity" in
`lean/doc/LEAN-SEMANTIC-DIFFERENCES.md`), and the expected output is in
`Sharedstate.stdout.expected`. Tasks, references and handles are kept
unchanged, and their contents are not examined. -/

open Lean.ShareCommon

unsafe def sameImpl {α : Type} (a b : α) : Bool := ptrEq a b

/-- Whether two values are the same object. -/
@[implemented_by sameImpl]
def same {α : Type} (_ _ : α) : Bool := false

/-- A string that is a separate object. -/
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

@[noinline] def numbers (n : Nat) : BaseIO (Array String) :=
  (Array.range n).mapM fun i => fresh (toString i)

/-- Shares two values in two calls with the same state. -/
def both {α β : Type} (a : α) (b : β) : ShareCommonM (α × β) := do
  let a ← withShareCommon a
  let b ← withShareCommon b
  return (a, b)

/-- As `both`, with the state that is made of persistent maps. -/
def bothPersistent {α β : Type} (a : α) (b : β) : PShareCommonM (α × β) := do
  let a ← withShareCommon a
  let b ← withShareCommon b
  return (a, b)

/-- Shares two values in two calls and prints whether they were the same
object before, and whether they are afterwards. -/
def pair {α : Type} [BEq α] (what : String) (make₁ make₂ : BaseIO α) :
    IO Unit := do
  let a ← make₁
  let b ← make₂
  let (a₁, b₁) := (both a b).run
  let (a₂, b₂) := (bothPersistent a b).run
  IO.println s!"{what}: equal {a == a₁ && b == b₁ && a == a₂ && b == b₂}, \
    same {same a b} then {same a₁ b₁} and {same a₂ b₂}"

def main : IO Unit := do
  let (n, c, t) := (both (5 : Nat) ('c', true)).run
  IO.println s!"scalars: {n} {c} {t}"
  pair "equal strings" (fresh "abc") (fresh "abc")
  pair "a literal and a new string" (return "abc") (fresh "abc")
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
  pair "long arrays" (numbers 3000) (numbers 3000)
  pair "byte arrays"
    (return (← fresh "bytes").toUTF8)
    (return (← fresh "byte").toUTF8.push 115)
  pair "different byte arrays"
    (return (← fresh "bytes").toUTF8) (return (← fresh "byteS").toUTF8)
  pair "float arrays"
    (return FloatArray.mk #[1.5, 2.5]) (return (FloatArray.mk #[1.5]).push 2.5)
  pair "different float arrays"
    (return FloatArray.mk #[0.0]) (return FloatArray.mk #[-0.0])
  pair "long lists" (strings 50000) (strings 50000)
  -- Subterms of values that are shared by different calls, and values that
  -- differ only in their constructor.
  let ok : Except String String := .ok (← fresh "abc")
  let error : Except String String := .error (← fresh "abc")
  let ((ok, error), list) :=
    (both (ok, error) [← fresh "abc", ← fresh "abd", ← fresh "abc"]).run
  match ok, error, list with
  | .ok a, .error b, [c, d, e] =>
    IO.println s!"subterms: {same a b} {same a c} {same c d} {same c e} \
      {same ok error} {a} {b} {list}"
  | _, _, _ => IO.println "subterms: not as built"
  -- A value that is shared twice, and a value that contains one that was
  -- shared before.
  let first ← strings 100
  let (once, (twice, longer)) :=
    (both first (first, (7, "head") :: first)).run
  IO.println s!"again: {same once twice} {same once longer.tail!} \
    {same once[0]!.2 longer[1]!.2} {longer.length}"
  -- Each state is a value. A call does not change the state that it is given.
  let empty : ShareCommon.State.{0} objectFactory := default
  let (a, state) := empty.shareCommon (← fresh "kept")
  let (b, _) := state.shareCommon (← fresh "kept")
  let (c, _) := empty.shareCommon (← fresh "kept")
  IO.println s!"states: {same a b} {same a c} {a} {b} {c}"
  -- Values that are kept unchanged and whose contents are not examined.
  let task ← IO.asTask (return (← fresh "t", ← fresh "t"))
  discard <| IO.wait task
  let (task', value) := (both task (← fresh "t")).run
  match task'.get with
  | .ok (x, y) =>
    IO.println s!"task: {same task task'} {same x y} {same x value} {x}"
  | .error e => IO.println s!"task: {e}"
  let ref ← IO.mkRef (← fresh "r", ← fresh "r")
  let (ref', value) := (both ref (← fresh "r")).run
  let (x, y) ← ref'.get
  IO.println s!"reference: {same ref ref'} {same x y} {same x value} {x}"
  -- A handle is kept unchanged, and the pairs are not shared with the objects
  -- that represent its state, which a read changes.
  IO.FS.writeFile "sharedstate_test.txt" "abc"
  let handle ← IO.FS.Handle.mk "sharedstate_test.txt" .read
  let pairs := (Array.range 64).map fun i => (0, i)
  let (handle', pairs) := (both handle pairs).run
  let bytes ← handle'.read 32
  IO.println s!"handle: {same handle handle'} {bytes.size} \
    {pairs.all fun pair => pair.1 == 0}"
  IO.FS.removeFile "sharedstate_test.txt"
