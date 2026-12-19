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

/-! An array does not reach what was pushed onto it to make another array.
The array `a` holds one promise. `branch` pushes a second one, and returns
only the task of its result: the longer array is dropped, and the second
promise with it, so the task gets `none`, as in Lean, although `a` is used
before and after. The capacity that `a` was made with makes no difference:
with room to spare, an array that updated a buffer in place would put the
second promise where `a` keeps it reachable. -/

@[noinline] def count (a : Array (IO.Promise Nat)) : IO Nat := do
  let mut n := 0
  for p in a do
    if !(← p.isResolved) then n := n + 1
  return n

@[noinline] def branch (a : Array (IO.Promise Nat)) :
    IO (Task (Option Nat) × Nat) := do
  let p ← IO.Promise.new
  let b := a.push p
  return (p.result?, ← count b)

@[noinline] def build (capacity : Nat) : IO (Array (IO.Promise Nat)) := do
  let a := Array.emptyWithCapacity capacity
  return a.push (← IO.Promise.new)

@[noinline] def check (capacity : Nat) : IO Unit := do
  let a ← build capacity
  let (t, n) ← branch a
  IO.println s!"{n} {← count a}"
  IO.println s!"{← IO.wait t} {← count a}"

def main : IO Unit := do
  check 1
  check 100
