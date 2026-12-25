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

/-! Checks that an array replaced by a store does not stay reachable until a
later store at the same index. `replace` takes the result task of the only
promise in `a`, stores another promise in its place and waits on that task.
The array `a` is then dropped together with the first promise, so the wait
returns `none` as in Lean. A compiler that merged the two stores into a
single store on `a` would keep `a`, and hence the promise, alive across the
wait, which would then never finish. -/

@[noinline] def replace (a : Array (IO.Promise Nat)) (i : Nat)
    (p : IO.Promise Nat) : IO (Array (IO.Promise Nat)) := do
  if h : i < a.size then
    let t := a[i].result?
    let b := a.set i p h
    let v ← IO.wait t
    IO.println s!"dropped: {v}"
    let q ← IO.Promise.new
    return b.set i q (by simpa [b] using h)
  return a

@[noinline] def mkArr : IO (Array (IO.Promise Nat)) := do
  return #[← IO.Promise.new]

def main : IO Unit := do
  let b ← replace (← mkArr) 0 (← IO.Promise.new)
  IO.println b.size
