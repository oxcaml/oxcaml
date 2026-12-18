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

/-! Arrays whose earlier versions are kept and read again after many updates
to later versions. The elements are small numbers, numbers too large to be
scalars, or a mixture of the two. Byte arrays, float arrays and versions
read and updated by tasks are also tested. Every version must keep its own
contents however the other versions are used. -/

def next (state : Nat) : Nat := (state * 1103515245 + 12345) % 2147483648

def checksum (a : Array Nat) : Nat :=
  a.foldl (fun h x => (h * 31 + x) % 1000003) a.size

/-- The elements: scalars, non-scalar numbers, a mixture of the two, or
scalars with an occasional non-scalar number. -/
def element (kind i : Nat) : Nat :=
  match kind with
  | 0 => i
  | 1 => 2 ^ 70 + i
  | 2 => if i % 3 == 0 then 2 ^ 65 * (i + 1) else i
  | _ => if i % 211 == 210 then 2 ^ 66 + i else i

/-- Every version created along the way. Most steps update the newest version
repeatedly, which Lean does in place. The other steps start again from an
older version. Versions are read while others are being updated. -/
def versions (kind size seed steps : Nat) : Array (Array Nat) × Nat :=
  Id.run do
  let mut all := #[(Array.range size).map (element kind)]
  let mut state := seed
  let mut seen := 0
  for i in [0:steps] do
    state := next state
    let pick := if state % 4 == 0 then (state / 8) % all.size else all.size - 1
    let mut a := all[pick]!
    let run := if (state / 16) % 5 == 0 then 3 * size + 40 else 1 + state % 3
    for j in [0:run] do
      state := next state
      let v := element kind (1000 * i + j)
      let pos := (state / 512) % (a.size + 1)
      a :=
        match (state / 64) % 8 with
        | 0 => a.push v
        | 1 => a.pop
        | 2 => a.modify pos (· + v)
        | 3 => a.swapIfInBounds pos ((state / 8192) % (a.size + 1))
        | 4 => if h : pos < a.size then a.set pos v else a.push v
        | 5 => a.modify pos (fun x => x * 3 + 1)
        | 6 =>
          if h : 1 < a.size then a.swap 0 (a.size - 1) (by omega) (by omega)
          else a.push v
        | _ => a.setIfInBounds pos (v + 1)
      if (state / 32768) % 7 == 0 then all := all.push a
    all := all.push a
    -- An older version, which the next steps may or may not go back to.
    seen := (seen * 31 + checksum all[(state / 4) % all.size]!) % 1000003
  return (all, seen)

/-- Reads every version twice, in both orders. -/
def summary (r : Array (Array Nat) × Nat) : List Nat :=
  let forward := r.1.toList.map checksum
  let backward := r.1.toList.reverse.map checksum
  [forward.foldl (· + ·) 0, backward.foldl (· + ·) 0, r.1.size, r.2]

/-- An array that is kept while a copy of it is updated far more times than
it has elements. The kept array is read from time to time. -/
def longLived (kind size : Nat) : List Nat := Id.run do
  let keep := (Array.range size).map (element kind)
  let mut work := keep
  let mut middle := keep
  let mut seen := 0
  for i in [0:20 * size + 100] do
    work := work.modify (i % size) (· + element kind i)
    if i % 2 == 0 then work := work.swapIfInBounds (i % size) ((7 * i) % size)
    if i == 5 * size then middle := work
    if i % (3 * size + 1) == 0 then
      seen := (seen * 31 + checksum keep + checksum middle) % 1000003
  return [checksum keep, checksum middle, checksum work, seen]

/-- An array of small numbers is updated far more times than it has elements,
and versions of it are kept along the way. A number that is not small is then
stored in it. The same is then done starting from some of the kept
versions. -/
def lateBig (size : Nat) : List Nat := Id.run do
  let mut a := Array.replicate size 1
  let mut kept := #[a]
  for i in [0:5 * size + 50] do
    a := a.modify (i % size) (· + i)
    if i % (size / 2 + 3) == 0 then kept := kept.push a
    if i % (2 * size + 1) == 0 then a := (a.push i).swapIfInBounds 0 (i % size)
  let small := a
  a := a.setIfInBounds (size / 2) (2 ^ 80)
  kept := kept.push a
  for i in [0:3 * size + 50] do
    a := a.modify ((7 * i) % size) (· + i)
    if i % (size + 5) == 0 then kept := kept.push a
  let mut b := (kept[1]!.push (2 ^ 70)).pop
  let mut c := kept[kept.size / 2]!
  for i in [0:2 * size + 40] do
    b := b.modify (i % size) (· * 2)
    c := c.swapIfInBounds (i % size) ((3 * i) % size)
    if i == size + 20 then
      b := b.setIfInBounds 0 (2 ^ 90 + i)
      c := c.push (2 ^ 64)
      kept := (kept.push b).push c
  return kept.toList.map checksum ++
    [checksum small, checksum a, checksum b, checksum c]

def byteChecksum (a : ByteArray) : Nat :=
  a.foldl (fun h x => (h * 31 + x.toNat) % 1000003) a.size

def floatChecksum (a : FloatArray) : Nat :=
  a.foldl (fun h x => (h * 31 + x.toUInt64.toNat) % 1000003) a.size

def byteVersions (size seed steps : Nat) : List Nat := Id.run do
  let mut all := #[ByteArray.mk ((Array.range size).map (·.toUInt8))]
  let mut state := seed
  let mut seen := 0
  for i in [0:steps] do
    state := next state
    let pick := if state % 4 == 0 then (state / 8) % all.size else all.size - 1
    let mut a := all[pick]!
    let run := if (state / 16) % 5 == 0 then size + 40 else 1 + state % 3
    for j in [0:run] do
      state := next state
      let v := (i + 7 * j).toUInt8
      let pos := (state / 512) % (a.size + 1)
      a :=
        match (state / 64) % 6 with
        | 0 => a.push v
        | 1 => if pos < a.size then a.set! pos v else a
        | 2 => if a.size > 40 then a.extract 1 (a.size / 2) else a ++ a
        | 3 => a.copySlice (pos / 2) a pos 5
        | 4 => (a.push v).set! 0 (v + 1)
        | _ => if pos < a.size then a.set! pos (a.get! pos + v) else a.push v
    all := all.push a
    seen := (seen * 31 + byteChecksum all[(state / 4) % all.size]!) % 1000003
  let sums := all.toList.map byteChecksum
  return [sums.foldl (· + ·) 0, sums.reverse.foldl (· * 3 + ·) 0 % 1000003,
    all.size, seen]

def floatVersions (size seed steps : Nat) : List Nat := Id.run do
  let mut all := #[FloatArray.mk ((Array.range size).map (·.toFloat))]
  let mut state := seed
  let mut seen := 0
  for i in [0:steps] do
    state := next state
    let pick := if state % 4 == 0 then (state / 8) % all.size else all.size - 1
    let mut a := all[pick]!
    let run := if (state / 16) % 5 == 0 then 3 * size + 40 else 1 + state % 3
    for j in [0:run] do
      state := next state
      let v := (1000 * i + j).toFloat
      let pos := (state / 512) % (a.size + 1)
      a :=
        match (state / 64) % 4 with
        | 0 => a.push v
        | 1 => if pos < a.size then a.set! pos v else a
        | 2 =>
          if pos < a.size then a.set! pos (a.get! pos * 2 + 1) else a.push v
        | _ => (a.push v).set! 0 (v + 1)
    all := all.push a
    seen := (seen * 31 + floatChecksum all[(state / 4) % all.size]!) % 1000003
  let sums := all.toList.map floatChecksum
  return [sums.foldl (· + ·) 0, sums.reverse.foldl (· * 3 + ·) 0 % 1000003,
    all.size, seen]

/-- Tasks that each update a private version of an array shared by all of
them, or of an earlier version of that array, while the other tasks read
both arrays. -/
def acrossTasks (kind : Nat) : List Nat :=
  let old := (Array.range 50).map (element kind)
  let new := Id.run do
    let mut a := old
    for i in [0:200] do
      a := a.modify (i % 50) (· + element kind i) |>.push (element kind i)
    return a
  let bytes := ByteArray.mk ((Array.range 60).map (·.toUInt8))
  let bytes' := (bytes.set! 3 99).push 7
  let tasks := (List.range 8).map fun n => Task.spawn fun _ => Id.run do
    let mut a := if n % 2 == 0 then old else new
    let mut b := if n % 2 == 0 then bytes' else bytes
    let mut seen := 0
    for i in [0:300] do
      a := a.modify ((n + i) % a.size) (· * 3 + element kind (n * i))
      if i % 7 == n then a := a.pop
      if i % 5 == 0 then a := a.swapIfInBounds (i % a.size) (n % a.size)
      b := b.set! ((n * i) % b.size) (n + i).toUInt8
      if i % 11 == 0 then b := b ++ bytes
      if i % 50 == n then
        seen := (seen * 31 + checksum old + checksum new + byteChecksum bytes
          + byteChecksum bytes') % 1000003
    return [checksum a, byteChecksum b, seen]
  tasks.flatMap (·.get) ++
    [checksum old, checksum new, byteChecksum bytes, byteChecksum bytes']

/-- Two stores at one index, where the array in between is kept as well. -/
@[noinline] def storeTwice (a : Array Nat) (i : Nat) (h : i < a.size) :
    Array Nat × Array Nat × Nat :=
  let v := a[i]
  let b := a.set i 0
  let c := b.set i (v + 1) (by rw [Array.size_set]; exact h)
  (b, c, v)

/-- [Array.modify] stores twice at one index, and nothing else refers to the
array in between. The function passed to it reads the array being
modified. -/
@[noinline] def modifyReading (a : Array Nat) (i : Nat) : Array Nat :=
  a.modify i (fun x => x + a[0]! + a[a.size - 1]!)

def stores : List String := Id.run do
  let a := (Array.range 6).map (element 2)
  let (b, c, v) := storeTwice a 3 (by simp [a])
  let d := modifyReading a 2
  let e := modifyReading (modifyReading d 0) 5
  return [toString a, toString b, toString c, toString v, toString d,
    toString e, toString (modifyReading a 9)]

def results : List String :=
  [ toString (summary (versions 0 8 1 150)),
    toString (summary (versions 1 8 2 150)),
    toString (summary (versions 2 8 3 150)),
    toString (summary (versions 0 0 4 100)),
    toString (summary (versions 2 300 5 40)),
    toString (summary (versions 1 40 6 300)),
    toString (summary (versions 3 8 7 200)),
    toString (summary (versions 3 150 8 60)),
    toString (lateBig 5), toString (lateBig 100), toString (lateBig 700),
    toString (longLived 0 5), toString (longLived 1 7),
    toString (longLived 2 300), toString (longLived 0 1000),
    toString (byteVersions 8 1 300), toString (byteVersions 200 2 100),
    toString (floatVersions 8 3 300), toString (floatVersions 100 4 60),
    toString (acrossTasks 0), toString (acrossTasks 1),
    toString (acrossTasks 2) ] ++ stores
