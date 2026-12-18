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

/-! Checks `Runtime.deepCopy`. The copy is equal to the original and shares
nothing with it, sharing within the value is preserved, and an error is
returned for values that cannot be copied. Closures are tested in
runtime_checks.ml instead, because Lean's interpreter, whose output this test
is compared with, cannot copy its own closures. The test removes the file
that it creates. -/

unsafe def sameImpl {α : Type} (a b : α) : Bool := ptrEq a b

/-- Whether two values are the same object. -/
@[implemented_by sameImpl]
def same {α : Type} (_ _ : α) : Bool := false

structure Mixed where
  name : String
  data : Array Nat
  byte : UInt8
  flag : Bool
  float : Float
  word : UInt64
  big : Nat
  deriving BEq

@[noinline] def fresh (s : String) : String := String.ofList s.toList

def check {α : Type} [BEq α] (what : String) (a : α) : IO Unit := do
  let b ← Runtime.deepCopy a
  IO.println s!"{what}: equal {a == b}"

/-- For values that are objects. -/
def checkFresh {α : Type} [BEq α] (what : String) (a : α) : IO Unit := do
  let b ← Runtime.deepCopy a
  IO.println s!"{what}: equal {a == b}, same {same a b}"

def refused (what : String) (act : IO Unit) : IO Unit := do
  match ← act.toBaseIO with
  | .ok _ => IO.println s!"{what}: copied"
  | .error e => IO.println s!"{what}: {e}"

/-- A value that a task holds and that holds the task. -/
inductive Tree where
  | leaf
  | node (t : Task (Option Tree))
  deriving Inhabited

@[noinline] def delayed (s : String) : Thunk String :=
  Thunk.mk fun _ => s ++ "!"

def main : IO Unit := do
  check "small Nat" (5 : Nat)
  check "negative Int" (-7 : Int)
  check "Char" 'λ'
  check "Bool" true
  check "Float" (3.25 : Float)
  check "UInt64" (0xc0ffee : UInt64)
  checkFresh "big Nat" ((2 : Nat) ^ 100)
  checkFresh "big Int" (-(2 : Int) ^ 100)
  checkFresh "String" (fresh "hello λ world")
  check "empty String" ""
  checkFresh "Array" (#[1, 2, 3].push 4 : Array Nat)
  check "empty Array" (#[] : Array Nat)
  checkFresh "nested Array"
    (#[#["a"], #["b", "c"]].push #[] : Array (Array String))
  checkFresh "ByteArray" (fresh "scalar data").toUTF8
  checkFresh "FloatArray" (FloatArray.mk #[1.5, 2.5, 3.5])
  checkFresh "List" (List.range 10 |>.map (· + 1))
  checkFresh "Option" (some (fresh "x"))
  checkFresh "structure"
    ({ name := fresh "s", data := #[1, 2], byte := 42, flag := true,
       float := 2.5, word := 2 ^ 63 + 1, big := 2 ^ 80 } : Mixed)
  check "long List" (List.range 300000)
  -- Sharing within the value.
  let s := fresh "abc"
  let (a, b, c) ← Runtime.deepCopy (s, s, #[s, fresh "abd"])
  IO.println s!"sharing: {same a s} {same a b} {same a c[0]!} {a} {c}"
  -- An array that was updated, and whose older version is still used.
  let old := #[fresh "p", fresh "q"]
  let new := old.set! 0 "r"
  let (old', new') ← Runtime.deepCopy (old, new)
  IO.println s!"versions: {old'} {new'} {old} {new} {same old' old}"
  IO.println s!"updates: {old'.push "t"} {new'.set! 1 "u"} {old'} {new'} {old}"
  -- Tasks and thunks whose values have been computed.
  let pure := Task.pure (fresh "pure")
  let pure' ← Runtime.deepCopy pure
  IO.println s!"Task.pure: {pure'.get} {same pure pure'} \
    {same pure.get pure'.get} {← IO.hasFinished pure'}"
  let spawned := Task.spawn fun _ => fresh "spawned"
  discard <| IO.wait spawned
  let (spawned', value') ← Runtime.deepCopy (spawned, spawned.get)
  IO.println s!"finished Task: {spawned'.get} {same spawned spawned'} \
    {same spawned.get value'} {same spawned'.get value'} \
    {← IO.hasFinished spawned'}"
  let thunk := delayed "lazy"
  refused "unevaluated Thunk" do discard <| Runtime.deepCopy (delayed "never")
  IO.println s!"Thunk: {thunk.get}"
  let (thunk', value') ← Runtime.deepCopy (thunk, thunk.get)
  IO.println s!"evaluated Thunk: {thunk'.get} {same thunk thunk'} \
    {same thunk.get value'} {same thunk'.get value'}"
  let purer ← Runtime.deepCopy (Thunk.pure (fresh "pure"))
  IO.println s!"Thunk.pure: {purer.get}"
  -- Promises.
  let promise ← IO.Promise.new (α := String)
  refused "unresolved Promise" do discard <| Runtime.deepCopy promise
  refused "unfinished Task" do discard <| Runtime.deepCopy promise.result?
  refused "nested unfinished Task" do
    discard <| Runtime.deepCopy ("abc", #[1, 2, 3], promise.result?)
  -- The last field is copied first, so the error is reported for its contents.
  refused "Ref, then unfinished Task" do
    discard <| Runtime.deepCopy (← IO.mkRef 0, promise.result?)
  promise.resolve (fresh "resolved")
  let (promise', result') ← Runtime.deepCopy (promise, promise.result?)
  IO.println s!"Promise: {← promise'.isResolved} {promise'.result?.get} \
    {same promise promise'} {same promise'.result? result'} \
    {same promise.result? result'}"
  let (result', promise') ← Runtime.deepCopy (promise.result?, promise)
  IO.println s!"Promise, the other way: {same promise'.result? result'}"
  -- A cycle through a task: the copy of the task is in the copy of its value.
  let cyclic ← IO.Promise.new (α := Tree)
  cyclic.resolve (.node cyclic.result?)
  let task' ← Runtime.deepCopy cyclic.result?
  match task'.get with
  | some (.node inner) =>
    IO.println s!"cycle through a Task: {same task' cyclic.result?} \
      {same task' inner}"
  | _ => IO.println "cycle through a Task: not a node"
  -- Values that cannot be copied.
  refused "Ref" do discard <| Runtime.deepCopy (← IO.mkRef 0)
  refused "nested Ref" do discard <| Runtime.deepCopy [some (← IO.mkRef 0)]
  let file : System.FilePath := "deepcopy_test.txt"
  IO.FS.writeFile file "contents"
  refused "Handle" do
    discard <| Runtime.deepCopy (← IO.FS.Handle.mk file .read)
  IO.FS.removeFile file
