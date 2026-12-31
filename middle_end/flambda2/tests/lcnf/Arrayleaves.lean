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

/-! Arrays, byte arrays and float arrays whose elements span several blocks.
An array is a tree of blocks of 32 elements, or of 256 bytes. The sizes
tested are those around which an array gains a block or a level, and the
ranges start and end both inside blocks and at block boundaries. -/

def mix (h x : Nat) : Nat := (h * 31 + x) % 1000000007

def sumA (a : Array Nat) : Nat := a.foldl mix 7

@[noinline] def build (n : Nat) : Array Nat := Id.run do
  let mut a := #[]
  for i in [0:n] do a := a.push (i * i % 1009)
  return a

@[noinline] def arrayChecks (n : Nat) : List Nat := Id.run do
  let a := build n
  let mut out := [sumA a, a.size]
  let mut s := 7
  for x in a do s := mix s x
  out := s :: out
  let mut t := 7
  for i in [0:n] do t := mix t a[i]!
  out := t :: out
  -- Updates of arrays that are used again afterwards.
  let mut b := a
  for i in [0, 1, 31, 32, 33, n / 2, n - 33, n - 32, n - 2, n - 1] do
    b := b.setIfInBounds i (i + 5000)
  out := sumA a :: sumA b :: out
  let c := (b.swapIfInBounds 0 (n - 1)).swapIfInBounds 3 4
  let c := c.swapIfInBounds 31 32
  out := sumA b :: sumA c :: out
  let mut d := c
  for _ in [0:n / 2 + 1] do d := d.pop
  out := sumA c :: sumA d :: d.size :: out
  for i in [0:40] do d := d.push i
  out := sumA d :: out
  let r := (Array.replicate n 3).setIfInBounds (n / 3) 9
  out := sumA (a.map (· + 1)) :: sumA a.reverse :: sumA a.toList.toArray
    :: sumA (a.extract (n / 4) (n - n / 4)) :: sumA (a ++ r) :: sumA r :: out
  return out.reverse

@[noinline] def buildB (n : Nat) : ByteArray := Id.run do
  let mut a := ByteArray.empty
  for i in [0:n] do a := a.push (i * 7 % 251).toUInt8
  return a

def sumB (b : ByteArray) : Nat :=
  b.foldl (fun h x => mix h x.toNat) (7 + b.size)

def words (b : ByteArray) (i : USize) : Nat :=
  let w16 := if h : i.toNat + 2 ≤ b.size then (b.ugetUInt16LE i h).toNat else 0
  let w32 := if h : i.toNat + 4 ≤ b.size then (b.ugetUInt32LE i h).toNat else 0
  let w64 := if h : i.toNat + 8 ≤ b.size then (b.ugetUInt64LE i h).toNat else 0
  mix (mix w16 w32) w64

def setWords (b : ByteArray) (i : USize) : ByteArray :=
  let b := if h : i.toNat + 8 ≤ b.size then
    b.usetUInt64LE i 0x0102030405060708 h else b
  let b := if h : i.toNat + 4 ≤ b.size then
    b.usetUInt32LE i 0xa1a2a3a4 h else b
  if h : i.toNat + 2 ≤ b.size then b.usetUInt16LE i 0xfffe h else b

/-- How two byte arrays compare, in each of the three ways. -/
def order (a b : ByteArray) : Nat :=
  (match compare a b with | .lt => 100 | .eq => 200 | .gt => 300)
    + (if a < b then 10 else 0) + (if a == b then 1 else 0)

/-- Comparisons of [a] with arrays that differ from it at one index, or only
in size. -/
@[noinline] def orders (a : ByteArray) : List Nat :=
  let n := a.size
  let changed := [0, 255, 256, 257, n / 2, n - 1].filterMap fun i =>
    if h : i < n then
      let b := a.set! i (a[i] + 1)
      some (order a b * 1000 + order b a)
    else none
  changed ++ [order a a, order a (a.extract 0 n), order a (a.push 0),
    order (a.push 0) a, order a (a.shrink (n / 2)), order (a.shrink 255) a,
    order a ((a.shrink 256).push 255), order ByteArray.empty a]

@[noinline] def byteChecks (n : Nat) : List Nat :=
  let a := buildB n
  let viaGet := Id.run do
    let mut s := 7 + n
    for i in [0:n] do s := mix s a[i]!.toNat
    return s
  let b := [0, 1, 255, 256, 257, n / 2, n - 257, n - 256, n - 1].foldl
    (fun b i => if i < b.size then b.set! i 200 else b) a
  let other := buildB 700
  [a.size, sumB a, viaGet, sumB b, sumB a,
   sumB (a ++ other), sumB (other ++ a), sumB (a ++ a),
   sumB (a.extract (n / 3) (n - n / 5)), sumB (a.extract 250 260),
   sumB (a.extract 0 n), sumB (a.extract 5 1000000), sumB (a.extract 256 512),
   -- Into the middle, across the end, from a source that is too short, from
   -- beyond the end, and the whole array.
   sumB (other.copySlice 100 a (n / 2) 300),
   sumB (other.copySlice 0 a (n - 3) 600),
   sumB (other.copySlice 690 a 255 50),
   sumB (other.copySlice 3 a (n + 10) 5),
   sumB (a.copySlice 0 ByteArray.empty 0 n),
   sumB (a.copySlice 0 other 256 n),
   (hash a).toNat, (hash b).toNat, if a == b then 1 else 0,
   if a == a.extract 0 n then 1 else 0,
   sumA (a.data.map (·.toNat)), sumB ⟨a.data⟩, sumB (a.shrink (n / 2)),
   sumB (a.shrink (n - 1)), sumB (a.shrink 257), sumB (a.shrink 256),
   sumB (a.shrink 1), sumB (a.shrink 0), sumB (a.shrink n),
   sumB ((a.shrink (n / 3)).push 7), sumB a,
   sumB (ByteArray.replicate n 9), sumB ((ByteArray.replicate n 9).push 1),
   words a 0, words a 249, words a 254, words a 255, words a 256,
   words a (n - 8).toUSize, sumB (setWords a 250), sumB (setWords a 255),
   sumB (setWords a (n - 8).toUSize), sumB a]

/-- Characters of one to four bytes, spaced so that in a long string each kind
straddles the end of some block of 256 bytes. -/
def character (i : Nat) : Char :=
  if i % 4 == 0 then 'é' else if i % 7 == 3 then '€'
  else if i % 11 == 5 then '😀' else Char.ofNat (97 + i % 26)

@[noinline] def stringChecks (n : Nat) : List Nat :=
  let s := String.ofList ((List.range n).map character)
  let bytes := s.toUTF8
  let back := String.fromUTF8? bytes
  let broken := if bytes.isEmpty then none else
    String.fromUTF8? (bytes.set! (bytes.size / 2) 255)
  -- For each of the 16 lengths around the end of each of the first blocks,
  -- whether the prefix of that length consists of whole characters and so
  -- is valid text.
  let whole (stop : Nat) : Nat := (List.range 16).foldl
    (fun bits d =>
      2 * bits + if (String.fromUTF8? (bytes.extract 0 (stop - 8 + d))).isSome
        then 1 else 0)
    0
  -- The text from the first character that starts in the second block.
  let rest := (List.range 4).filterMap fun d =>
    String.fromUTF8? (bytes.extract (256 + d) bytes.size)
  [bytes.size, sumB bytes, (back.map (·.length)).getD 0,
   if back == some s then 1 else 0, if broken.isSome then 1 else 0,
   whole 256, whole 512, whole 768, whole 1024, whole 4096,
   rest.length, (rest.head?.map (·.length)).getD 0]

@[noinline] def buildF (n : Nat) : FloatArray := Id.run do
  let mut a := FloatArray.empty
  for i in [0:n] do a := a.push (i.toFloat * 0.5)
  return a

@[noinline] def floatChecks (n : Nat) : List Float :=
  let a := buildF n
  let viaGet := Id.run do
    let mut s := 0.0
    for i in [0:n] do s := s + a[i]! * (i % 7).toFloat
    return s
  let b := [0, 31, 32, 33, n / 2, n - 33, n - 1].foldl
    (fun b i => if i < b.size then b.set! i 0.25 else b) a
  [a.size.toFloat, a.foldl (· + ·) 0, viaGet, b.foldl (· + ·) 0,
   a.foldl (· + ·) 0, a.data.foldl (· + ·) 0,
   (FloatArray.mk a.data).foldl (· + ·) 0]

def files : IO Unit := do
  let path : System.FilePath := "arrayleaves.bin"
  let a := buildB 70000
  IO.FS.writeBinFile path a
  let whole ← IO.FS.readBinFile path
  IO.println s!"file: {whole.size} {whole == a}"
  -- Reading in pieces that end inside blocks.
  let h ← IO.FS.Handle.mk path .read
  let mut pieces := ByteArray.empty
  repeat
    let piece ← h.read 1000
    if piece.isEmpty then break
    pieces := pieces ++ piece
  IO.println s!"in pieces: {pieces.size} {pieces == a}"
  let h ← IO.FS.Handle.mk path .write
  h.write (a.extract 100 600)
  h.write (a.extract 60000 70000)
  h.flush
  let parts ← IO.FS.readBinFile path
  IO.println s!"parts: {parts.size} \
    {parts == a.extract 100 600 ++ a.extract 60000 70000}"
  IO.FS.removeFile path

def main : IO Unit := do
  for n in [0, 1, 31, 32, 33, 64, 65, 1023, 1024, 1025, 1056, 1057, 1088,
      1089, 32800, 32801, 40000] do
    IO.println s!"array {n}: {arrayChecks n}"
  for n in [0, 1, 255, 256, 257, 512, 513, 8191, 8192, 8193, 8448, 8449,
      70000, 262400, 262401, 300000] do
    IO.println s!"bytes {n}: {byteChecks n}"
  for n in [0, 1, 255, 256, 257, 513, 8449, 70000] do
    IO.println s!"orders {n}: {orders (buildB n)}"
  for n in [0, 1, 85, 86, 139, 140, 141, 255, 256, 257, 6000] do
    IO.println s!"string {n}: {stringChecks n}"
  for n in [0, 1, 32, 33, 1056, 1057, 33000] do
    IO.println s!"floats {n}: {floatChecks n}"
  files
