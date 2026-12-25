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

/-! Checks that an array keeps only its own elements reachable. A promise that
`pop` removes from the only array containing it, or that `set` replaces in
that array, is dropped while the array is still in use, and a task waiting
for it receives `none` as in Lean. The arrays have 3 elements, which fit in
one block, or 70, which span several. -/

@[noinline] def fill (n : Nat) : IO (Array (IO.Promise Nat)) := do
  let mut a := #[]
  for _ in [0:n] do a := a.push (← IO.Promise.new)
  return a

@[noinline] def count (a : Array (IO.Promise Nat)) : IO Nat := do
  let mut n := 0
  for p in a do
    if !(← p.isResolved) then n := n + 1
  return n

@[noinline] def popped (n : Nat) : IO Unit := do
  let a ← fill n
  let some p := a.back? | return
  let result := p.result?
  let rest := a.pop
  IO.println s!"popped from {n}: {← IO.wait result} {← count rest}"

@[noinline] def replaced (n i : Nat) : IO Unit := do
  let a ← fill n
  let some p := a[i]? | return
  let result := p.result?
  let a := a.set! i (← IO.Promise.new)
  IO.println s!"replaced at {i} of {n}: {← IO.wait result} {← count a}"

@[noinline] def swappedOut (n i : Nat) : IO Unit := do
  let a ← fill n
  let some p := a[i]? | return
  let result := p.result?
  let a := (a.swapIfInBounds i (n - 1)).pop
  IO.println s!"swapped from {i} of {n} and popped: {← IO.wait result} \
    {← count a}"

def main : IO Unit := do
  popped 3
  popped 70
  -- With 33 elements, the last element is alone in the second block.
  popped 33
  replaced 3 1
  replaced 70 5
  replaced 70 69
  swappedOut 3 0
  swappedOut 70 40
