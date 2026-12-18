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

/-! Edge cases of the runtime: files opened one after another, deep copies,
unchecked byte array reads, extreme exponents, scalar addresses and huge
string positions. The test removes the file that it creates. -/

unsafe def addrImpl (x : Nat) : USize := ptrAddrUnsafe x

@[implemented_by addrImpl]
opaque addr (x : Nat) : USize

unsafe def boolAddrImpl (x : Bool) : USize := ptrAddrUnsafe x

@[implemented_by boolAddrImpl]
opaque boolAddr (x : Bool) : USize

unsafe def pairAddrImpl (x : Nat × String) : USize := ptrAddrUnsafe x

@[implemented_by pairAddrImpl]
opaque pairAddr (x : Nat × String) : USize

@[noinline] def mkPair (n : Nat) : Nat × String := (n, toString n)

def floats : List Float :=
  [0.0, -0.0, 1.5, -2.0, 0.0 / 0.0, 1.0 / 0.0, -1.0 / 0.0]

def smallExponents : List Int :=
  [2 ^ 31 - 1, -(2 ^ 31), 2000, -2000, 1074, -1074, 149, -149, 0]

def exponents : List Int :=
  [2 ^ 31 - 1, 2 ^ 31, -(2 ^ 31), -(2 ^ 31) - 1, 2 ^ 40, -(2 ^ 40), 2 ^ 70,
   -(2 ^ 70)]

def main : IO Unit := do
  -- Each handle is dropped before the next file is opened.
  let file : System.FilePath := "runtimeedges_test.txt"
  IO.FS.writeFile file "line\n"
  let mut lines := 0
  for _ in [0:600] do
    let h ← IO.FS.Handle.mk file .read
    if (← h.getLine) == "line\n" then lines := lines + 1
  IO.println s!"opened 600, read {lines}"
  let mut written := 0
  for i in [0:600] do
    IO.FS.writeFile file s!"{i}\n"
    written := written + 1
  IO.println s!"wrote {written}: {repr (← IO.FS.readFile file)}"
  let h ← IO.FS.Handle.mk file .read
  try
    let b ← h.read (USize.ofNat (2 ^ 64 - 1))
    IO.println s!"huge read {b.size}"
  catch e => IO.println s!"huge read: {e}"
  IO.FS.removeFile file
  -- Runtime.deepCopy
  IO.println (← Runtime.deepCopy [1, 2, 3])
  IO.println (← Runtime.deepCopy "copied")
  IO.println (← Runtime.deepCopy (5 : Nat))
  IO.println (← Runtime.deepCopy (2 ^ 100 : Nat))
  -- Unchecked reads, in bounds.
  let bytes := ByteArray.mk #[1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
  if h : (1 : USize).toNat + 8 ≤ bytes.size then
    IO.println s!"u64 {bytes.ugetUInt64LE 1 h}"
  if h : (6 : USize).toNat + 4 ≤ bytes.size then
    IO.println s!"u32 {bytes.ugetUInt32LE 6 h}"
  if h : (8 : USize).toNat + 2 ≤ bytes.size then
    IO.println s!"u16 {bytes.ugetUInt16LE 8 h}"
  -- Float.scaleB with extreme exponents. For exponents beyond 32 bits, Lean's
  -- own runtime is correct only for +0.0 and positive finite numbers, so the
  -- other numbers are tested in runtime_checks.ml.
  for x in floats do
    IO.println s!"scaleB {x}: {smallExponents.map x.scaleB}"
    IO.println s!"scaleB32 {x}: {smallExponents.map x.toFloat32.scaleB}"
  for x in [0.0, 1.5, 1e300, 5e-324] do
    IO.println s!"scaleB {x}: {exponents.map x.scaleB}"
  for x in [0.0, 1.5, 1e30, 1e-40] do
    IO.println s!"scaleB32 {x}: {exponents.map x.toFloat32.scaleB}"
  -- Scalars are at odd addresses, objects at even ones.
  IO.println s!"addr {[0, 1, 2, 5, 1000].map addr}"
  IO.println s!"bool addr {boolAddr false} {boolAddr true}"
  IO.println s!"object addr even {pairAddr (mkPair 7) % 2 == 0}"
  -- String positions near and beyond the largest small number.
  let big : Nat := 2 ^ 62 - 1
  let ss := "xabc".toRawSubstring.drop 1
  IO.println s!"substring get {Substring.Raw.Internal.get ss ⟨big⟩}"
  IO.println s!"substring get big {Substring.Raw.Internal.get ss ⟨2 ^ 64⟩}"
  IO.println s!"substring get 1 {Substring.Raw.Internal.get ss ⟨1⟩}"
  let ex := Substring.Raw.Internal.extract ss ⟨1⟩ ⟨big⟩
  IO.println s!"substring extract {ex.toString}"
  let ex := Substring.Raw.Internal.extract ss ⟨big⟩ ⟨big + 5⟩
  IO.println s!"substring extract far {repr ex.toString}"
  let prev p := (Substring.Raw.Internal.prev ss ⟨p⟩).byteIdx
  IO.println s!"substring prev {prev big} {prev (2 ^ 64)} {prev 0} {prev 2}"
  IO.println s!"next {(String.Pos.Raw.next "abc" ⟨big⟩).byteIdx}"
  IO.println s!"get {String.Pos.Raw.get "abc" ⟨big⟩}"
  -- Trailing zeros of a number with many zero limbs.
  IO.println s!"trailing zeros {(2 ^ 100000 * 3 : Nat).trailingZeros}"
