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

/-! Direct calls to functions of the runtime that other tests reach only
through Lean's library, or not at all. These are updates of scalar arrays at
checked and unchecked indices, exact division, the string operations that
Lean keeps for its own bootstrapping, borrowed array accesses, comparisons of
bytes and conversions of small integers to 32-bit floats. Each function is
given inputs at the limits of what it accepts. -/

/-- Returns its argument. Lean's compiler does not inline this function, so
it cannot compute at compile time a result that depends on a call of it. -/
@[noinline] def input {α : Type} (a : α) : α := a

def bytes (b : ByteArray) : String := toString b.toList

def floats (a : FloatArray) : String := toString a.data.toList

/-- An update at an index that is proved here to be in range, so that Lean's
runtime does not check it (OxCaml's runtime does). -/
def uset (b : ByteArray) (i : USize) (v : UInt8) : ByteArray :=
  if h : i.toNat < b.size then b.uset i v h else b

def uset16 (b : ByteArray) (i : USize) (v : UInt16) : ByteArray :=
  if h : i.toNat + 2 ≤ b.size then b.usetUInt16LE i v h else b

def uset32 (b : ByteArray) (i : USize) (v : UInt32) : ByteArray :=
  if h : i.toNat + 4 ≤ b.size then b.usetUInt32LE i v h else b

def uset64 (b : ByteArray) (i : USize) (v : UInt64) : ByteArray :=
  if h : i.toNat + 8 ≤ b.size then b.usetUInt64LE i v h else b

def byteUpdates : List String :=
  let b : ByteArray := ⟨#[1, 2, 3, 4, 5, 6, 7, 8, 9]⟩
  let set := (b.set 0 200 (by decide)).set 8 255 (by decide)
  let unchecked := uset (uset b 0 17) 8 0
  let wide := uset64 (uset32 (uset16 b 0 0xBEEF) 2 0xDEADBEEF) 1
    0x0102030405060708
  [bytes set, bytes unchecked, bytes b, bytes wide,
   -- The original is still used: no update above may change it.
   bytes (uset64 b 1 0xFFFFFFFFFFFFFFFF), bytes (uset16 b 7 0x0100),
   bytes (uset32 b 5 0x80000001), bytes (uset b 9 1), bytes (uset64 b 2 0),
   bytes (b.shrink 3), bytes (b.shrink 0), bytes (b.shrink 9),
   bytes (b.shrink 100), toString (b.shrink 4).size,
   toString (b.getAsNat! 0), toString (b.getAsNat! 8)]

def floatUpdates : List String :=
  let a : FloatArray := ⟨#[1.5, -2.5, 0.0, 1e300]⟩
  let set := (a.set 0 (0.0 / 0.0) (by decide)).set 3 (-0.0) (by decide)
  let uset (a : FloatArray) (i : USize) (v : Float) : FloatArray :=
    if h : i.toNat < a.size then a.uset i v h else a
  let unchecked := uset (uset a 1 (1.0 / 0.0)) 2 5e-324
  [floats set, floats unchecked, floats (uset a 3 2.25), floats a]

def byteOrder : List String :=
  let mk (l : List UInt8) : ByteArray := ⟨l.toArray⟩
  let pairs : List (List UInt8 × List UInt8) :=
    [([], []), ([], [0]), ([0], []), ([1, 2], [1, 2]), ([1, 2], [1, 3]),
     ([1, 2], [1, 2, 0]), ([255], [0, 255]), ([127], [128]),
     ([0, 0, 0], [0, 0])]
  pairs.map fun (a, b) =>
    s!"{decide (mk a < mk b)} {decide (mk b < mk a)} {mk a == mk b}"

def exactDivision : List String :=
  let big : Nat := 3 ^ 200
  let x : Int := -(7 : Int) ^ 90
  [toString (Nat.divExact 12 4 (by decide)),
   toString (Nat.divExact 0 5 (by decide)),
   toString (Nat.divExact 7 1 (by decide)),
   toString (Nat.divExact (big * 12345) 12345 (Nat.dvd_mul_left ..)),
   toString (Nat.divExact (big * big) big (Nat.dvd_mul_left ..)),
   toString (Int.divExact (-12) 4 (by decide)),
   toString (Int.divExact 12 (-4) (by decide)),
   toString (Int.divExact (-12) (-4) (by decide)),
   toString (Int.divExact 0 (-7) (by decide)),
   toString (Int.divExact (x * 99) 99 (Int.dvd_mul_left ..)),
   toString (Int.divExact (x * x) x (Int.dvd_mul_left ..)),
   toString (Int.divExact (x * x) (-x) (Int.neg_dvd.mpr (Int.dvd_mul_left ..)))]

def nonNegative : List String :=
  let big : Int := (2 : Int) ^ 70
  [0, 1, -1, big, -big, 4611686018427387903, -4611686018427387904].map
    fun (x : Int) =>
      match Int.decNonneg x with
      | isTrue _ => "nonnegative"
      | isFalse _ => "negative"

def fixedWidthOfBitVec : List String :=
  [toString (UInt8.ofBitVec 0#8), toString (UInt8.ofBitVec 255#8),
   toString (UInt16.ofBitVec 65535#16), toString (UInt16.ofBitVec 256#16),
   toString (UInt32.ofBitVec 4294967295#32),
   toString (UInt64.ofBitVec 18446744073709551615#64),
   toString (USize.ofBitVec 0#System.Platform.numBits),
   toString (UInt8.ofNatLT (input 200) (by decide)),
   toString (UInt16.ofNatLT (input 40000) (by decide)),
   toString (USize.ofNatLT 4294967295 (by
     cases System.Platform.numBits_eq <;> simp_all [USize.size]))]

def bootstrapStrings : List String :=
  let s := "aé😀z"
  [String.Internal.intercalate ", " [],
   String.Internal.intercalate ", " ["only"],
   String.Internal.intercalate "" ["a", "b", "c"],
   String.Internal.intercalate "é😀" ["x", "", "y", ""],
   toString (String.Internal.nextWhile "   x  " Char.isWhitespace ⟨0⟩),
   toString (String.Internal.nextWhile "   x  " Char.isWhitespace ⟨4⟩),
   toString (String.Internal.nextWhile "ééé!" (· == 'é') ⟨0⟩),
   toString (String.Internal.nextWhile "ééé" (· == 'é') ⟨2⟩),
   toString (String.Internal.nextWhile "" Char.isAlpha ⟨0⟩),
   toString (String.Internal.nextWhile "abc" Char.isAlpha ⟨7⟩),
   toString (String.Pos.Raw.Internal.min ⟨3⟩ ⟨5⟩),
   toString (String.Pos.Raw.Internal.min ⟨5⟩ ⟨5⟩),
   toString (String.Pos.Raw.Internal.min ⟨9⟩ ⟨0⟩),
   toString (String.Pos.Raw.Internal.sub ⟨5⟩ ⟨3⟩),
   toString (String.Pos.Raw.Internal.sub ⟨3⟩ ⟨5⟩),
   toString (String.Pos.Raw.Internal.sub ⟨0⟩ ⟨0⟩),
   toString (String.Pos.Raw.Internal.sub ⟨2 ^ 64⟩ ⟨1⟩),
   toString (String.Pos.Raw.Internal.sub ⟨2 ^ 64 + 5⟩ ⟨2 ^ 64⟩),
   toString (String.Pos.Raw.Internal.sub ⟨7⟩ ⟨2 ^ 70⟩),
   toString (String.Pos.Raw.Internal.sub ⟨2 ^ 62⟩ ⟨1⟩),
   toString (String.Pos.Raw.Internal.sub ⟨2 ^ 62 - 1⟩ ⟨2 ^ 62⟩),
   toString (String.Internal.offsetOfPos s ⟨0⟩),
   toString (String.Internal.offsetOfPos s ⟨1⟩),
   toString (String.Internal.offsetOfPos s ⟨3⟩),
   toString (String.Internal.offsetOfPos s ⟨7⟩),
   toString (String.Internal.offsetOfPos s ⟨8⟩),
   toString (String.Internal.offsetOfPos s ⟨100⟩),
   String.Internal.pushn "ab" 'é' 3, String.Internal.pushn "" '😀' 2,
   String.Internal.pushn "ab" 'x' 0,
   toString (String.Internal.pushn "" 'q' 1000).length,
   toString ((List.range (s.utf8ByteSize + 1)).map fun i =>
     if h : i.toUSize.toNat < s.utf8ByteSize then
       (String.Internal.ugetUTF8Byte s i.toUSize h).toNat
     else 256)]

def sliceHashes : List String :=
  let s := "xxhello worldxx"
  let slice := (s.toSlice.drop 2).dropEnd 2
  let other := "hello world".toSlice
  [toString (hash slice == hash other),
   toString (hash slice == hash "hello world"),
   toString (hash "".toSlice == hash ("abc".toSlice.drop 3)),
   toString (hash (s.toSlice.take 2) == hash (s.toSlice.takeEnd 2)),
   toString (hash slice == hash (s.toSlice.drop 2))]

unsafe def borrowedAccessesUnsafe : List String :=
  let a := #["zero", "one", "two"]
  let n := #[10, 20, 30]
  let uget {α} [Inhabited α] (a : Array α) (i : USize) : α :=
    if h : i.toNat < a.size then a.ugetBorrowed i h else default
  [a.getInternalBorrowed 0 (by decide), a.getInternalBorrowed 2 (by decide),
   a.get!InternalBorrowed 1, a.get!InternalBorrowed 2,
   uget a 0, uget a 2, uget a 3,
   toString (n.getInternalBorrowed 1 (by decide)),
   toString (n.get!InternalBorrowed 0), toString (uget n 2),
   -- The array is used again afterwards.
   toString (a.push (a.get!InternalBorrowed 0)), toString a]

@[implemented_by borrowedAccessesUnsafe]
def borrowedAccesses : List String := []

def reprs : List String :=
  [USize.repr 0, USize.repr 4294967295, (USize.ofNat (2 ^ 32 - 1)).repr,
   toString (mixHash32 0 0 == mixHash32 0 0),
   toString (mixHash32 1 2 == mixHash32 2 1),
   toString (hash (input (2 ^ 64 : Nat)) == hash (2 ^ 64 : Nat)),
   toString (hash (input (2 ^ 64 : Nat)) == hash (2 ^ 64 + 1 : Nat)),
   toString (hash (input (0 : Nat))),
   toString (hash (input (12345678901234 : Nat)))]

/-- The 32-bit float of each number, and its bits. 16777217 is the smallest
number that is not a 32-bit float. -/
def toFloat32 : List String :=
  let text (x : Float32) : String := s!"{x} {x.toBits}"
  ([0, 1, -1, 127, -128, 100, -100] : List Int8).map (text ·.toFloat32) ++
  ([0, 1, -1, 2147483647, -2147483648, 16777216, 16777217, -16777217,
    123456789] : List Int32).map (text ·.toFloat32) ++
  ([0, 1, 255, 256, 32767, 32768, 65535] : List UInt16).map
    (text ·.toFloat32)

/-- Marks are hints about sharing and do not change the values. -/
def marks : List String :=
  let s := "linear".markLinear
  let b := (ByteArray.mk #[1, 2]).markLinear
  let a := #["x"].markLinear
  let f := (FloatArray.mk #[0.5]).markLinear
  [s.push '!', s, String.propagateMark s (s ++ "?"),
   String.propagateMark "plain" "other",
   bytes (b.push 3), bytes b, bytes (ByteArray.propagateMark b (b.push 4)),
   toString (a.push "y"), toString a,
   floats (f.push 1.5), floats (FloatArray.propagateMark f (f.push 2.5))]

def results : List String :=
  byteUpdates ++ floatUpdates ++ byteOrder ++ exactDivision ++ nonNegative ++
  fixedWidthOfBitVec ++ bootstrapStrings ++ sliceHashes ++ borrowedAccesses ++
  reprs ++ toFloat32 ++ marks
