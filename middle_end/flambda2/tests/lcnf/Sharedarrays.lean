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

/-! Arrays that are used again after they have been updated, which Lean must
therefore copy. Every version must keep its own contents. -/

def base : Array Nat := Array.range 8

/-- Every version made along the way, with operations chosen by [seed]. -/
def versions (seed steps : Nat) : Array (Array Nat) := Id.run do
  let mut all := #[base]
  let mut state := seed
  for i in [0:steps] do
    state := (state * 1103515245 + 12345) % 2147483648
    -- Usually the newest version, sometimes an older one.
    let pick := if state % 3 == 0 then (state / 8) % all.size else all.size - 1
    let a := all[pick]!
    let b :=
      match (state / 64) % 5 with
      | 0 => a.push i
      | 1 => a.pop
      | 2 => if a.size > 0 then a.set! ((state / 512) % a.size) (100 + i) else a
      | 3 => if a.size > 1 then a.swapIfInBounds 0 (a.size - 1) else a.push 7
      | _ => (a.push i).push (i + 1) |>.pop
    all := all.push b
  return all

def checksum (a : Array Nat) : Nat :=
  a.foldl (fun h x => (h * 31 + x) % 1000003) a.size

/-- Reads every version twice, in both orders. -/
def summary (all : Array (Array Nat)) : List Nat :=
  let forward := all.toList.map checksum
  let backward := all.toList.reverse.map checksum
  [forward.foldl (· + ·) 0, backward.foldl (· + ·) 0, all.size]

def interleaved : List String := Id.run do
  let a := Array.replicate 5 0
  let mut b := a
  let mut out := []
  for i in [0:5] do
    b := b.set! i (i + 1)
    -- [a] is still needed, and so is each intermediate [b].
    out := toString a[i]! :: toString b :: out
  let c := a.push 9
  let d := a.push 10
  return (toString c :: toString d :: toString a :: out).reverse

def longLived : List Nat := Id.run do
  let keep := Array.range 4
  let mut work := keep
  for i in [0:1000] do
    work := work.set! (i % 4) i
  return [checksum keep, checksum work, keep[3]!, work[3]!]

def results : List String :=
  [ toString (summary (versions 1 200)), toString (summary (versions 7 500)),
    toString (summary (versions 42 2000)),
    toString ((versions 3 40).toList.map (·.toList)) ] ++
    interleaved ++ [toString longLived]
