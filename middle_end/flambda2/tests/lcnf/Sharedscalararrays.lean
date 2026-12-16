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

/-! Byte arrays and float arrays that are used again after they have been
updated: every version has to keep its own contents. -/

def baseBytes : ByteArray := ⟨#[1, 2, 3, 4, 5, 6, 7, 8]⟩

def next (state : Nat) : Nat := (state * 1103515245 + 12345) % 2147483648

/-- Every version made along the way, with operations chosen by [seed]. -/
def byteVersions (seed steps : Nat) : Array ByteArray := Id.run do
  let mut all := #[baseBytes]
  let mut state := seed
  for i in [0:steps] do
    state := next state
    -- Usually the newest version, sometimes an older one.
    let pick := if state % 3 == 0 then (state / 8) % all.size else all.size - 1
    let a := all[pick]!
    let other := all[(state / 4096) % all.size]!
    let b :=
      match (state / 64) % 8 with
      | 0 => a.push i.toUInt8
      | 1 => if a.size > 0 then a.set! ((state / 512) % a.size) i.toUInt8 else a
      | 2 => a.extract 0 (a.size / 2 + 1)
      | 3 => a ++ other
      | 4 => other.copySlice ((state / 512) % 4) a ((state / 2048) % 6) 3
      | 5 => (a.push 9).push 10 |>.set! 0 (i + 1).toUInt8
      | 6 => a.copySlice 1 a 0 (a.size / 2)
      | _ => (a.push i.toUInt8).append (other.extract 1 3)
    all := all.push b
  return all

def byteChecksum (a : ByteArray) : Nat :=
  a.foldl (fun h x => (h * 31 + x.toNat) % 1000003) a.size

/-- Reads every version twice, in both orders. -/
def byteSummary (all : Array ByteArray) : List Nat :=
  let forward := all.toList.map byteChecksum
  let backward := all.toList.reverse.map byteChecksum
  [forward.foldl (· + ·) 0, backward.foldl (· + ·) 0, all.size]

def byteInterleaved : List String := Id.run do
  let a := ByteArray.mk (Array.replicate 5 0)
  let mut b := a
  let mut out := []
  for i in [0:5] do
    b := b.set! i (i + 1).toUInt8
    -- [a] is still needed, and so is each intermediate [b].
    out := toString a[i]! :: toString b.toList :: out
  let c := a.push 9
  let d := a.push 10
  return (toString c.toList :: toString d.toList :: toString a.toList
    :: toString (hash c != hash d) :: toString (c == d)
    :: toString (compare c d == .lt) :: out).reverse

def byteLongLived : List Nat := Id.run do
  let keep := baseBytes
  let mut work := keep
  for i in [0:1000] do
    work := work.set! (i % 8) i.toUInt8
  let mut grown := keep
  for i in [0:100000] do
    grown := grown.push i.toUInt8
  return [byteChecksum keep, byteChecksum work, keep[3]!.toNat,
    work[3]!.toNat, grown.size, byteChecksum grown, byteChecksum keep]

def byteStrings : List String :=
  let a := "héllo".toUTF8
  let b := a.push 33
  let c := a.set! 0 72
  [toString (String.fromUTF8! b), toString (String.fromUTF8! c),
   toString (String.fromUTF8! a), toString ((a.set! 1 255).validateUTF8),
   toString a.toList]

def baseFloats : FloatArray := ⟨#[0.5, 1.5, 2.5, 3.5]⟩

def floatVersions (seed steps : Nat) : Array FloatArray := Id.run do
  let mut all := #[baseFloats]
  let mut state := seed
  for i in [0:steps] do
    state := next state
    let pick := if state % 3 == 0 then (state / 8) % all.size else all.size - 1
    let a := all[pick]!
    let b :=
      match (state / 64) % 3 with
      | 0 => a.push i.toFloat
      | 1 =>
        if a.size > 0 then a.set! ((state / 512) % a.size) (i.toFloat / 4)
        else a
      | _ => (a.push 1.25).push (i.toFloat + 0.5) |>.set! 0 (i.toFloat * 2)
    all := all.push b
  return all

def floatChecksum (a : FloatArray) : Float :=
  a.foldl (fun h x => h * 0.5 + x) a.size.toFloat

def floatSummary (all : Array FloatArray) : List String :=
  let forward := all.toList.map floatChecksum
  let backward := all.toList.reverse.map floatChecksum
  [toString (forward.foldl (· + ·) 0), toString (backward.foldl (· + ·) 0),
   toString all.size]

def floatInterleaved : List String := Id.run do
  let a := baseFloats
  let mut b := a
  let mut out := []
  for i in [0:4] do
    b := b.set! i (i.toFloat + 10)
    out := toString a[i]! :: toString b.data :: out
  let c := a.push 9
  let d := a.push 10
  return (toString c.data :: toString d.data :: toString a.data :: out).reverse

def results : List String :=
  [ toString (byteSummary (byteVersions 1 200)),
    toString (byteSummary (byteVersions 7 500)),
    toString (byteSummary (byteVersions 42 2000)),
    toString ((byteVersions 3 40).toList.map (·.toList)) ] ++
    byteInterleaved ++ [toString byteLongLived] ++ byteStrings ++
    floatSummary (floatVersions 1 200) ++ floatSummary (floatVersions 5 1500) ++
    [toString ((floatVersions 3 30).toList.map (·.data))] ++ floatInterleaved
