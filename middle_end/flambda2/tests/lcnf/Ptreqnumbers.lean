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

/-! [ptrEq] does not read the address of either value. The address of an
object is eight times a number that the runtime assigns to the object when
its address is first read, as described under "Object identity" in
lean/doc/LEAN-SEMANTIC-DIFFERENCES.md. Consecutive numbers are assigned. The
addresses of two objects that are read one after the other therefore differ by
eight, whatever is compared with [ptrEq] in between. With Lean, the addresses
are those of the objects in memory. Ptreqnumbers.stdout.expected contains the
output of the program that OxCaml builds. -/

/-! The objects are created and their addresses are read by actions, so that
Lean's compiler cannot merge two of them. -/

/-- A new string. Lean's library has one string for each small number, so the
number is made large. -/
@[noinline] def fresh (n : Nat) : BaseIO String := pure (toString (n + 1000))

unsafe def addrImpl (s : String) : BaseIO USize := pure (ptrAddrUnsafe s)

@[implemented_by addrImpl]
opaque addr (s : String) : BaseIO USize

unsafe def sameImpl {α : Type} (a b : α) : Bool := ptrEq a b

@[implemented_by sameImpl]
def same {α : Type} (_ _ : α) : Bool := false

unsafe def sameListImpl {α : Type} (xs ys : List α) : Bool := ptrEqList xs ys

@[implemented_by sameListImpl]
def sameList {α : Type} (_ _ : List α) : Bool := false

def main : IO Unit := do
  let count ← (← IO.mkRef 1000).get
  let first ← fresh 0
  let before ← addr first
  let mut same_objects := 0
  let mut same_contents := 0
  let mut same_lists := 0
  for i in [0:count] do
    let x ← fresh i
    let y ← fresh i
    if same x x then same_objects := same_objects + 1
    if same x y then same_contents := same_contents + 1
    if sameList [x, y] [x, y] then same_lists := same_lists + 1
  let last ← fresh 1
  let after ← addr last
  IO.println s!"the same object: {same_objects} of {count}"
  IO.println s!"the same contents: {same_contents} of {count}"
  IO.println s!"the same lists: {same_lists} of {count}"
  IO.println s!"difference of the addresses: {after - before}"
