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

/-! Fixed-width integers, signed and unsigned: arithmetic, bitwise
operations, shifts, comparisons and conversions. -/

def u8s : List UInt8 := [0, 1, 7, 127, 128, 200, 255]
def u16s : List UInt16 := [0, 1, 300, 32767, 32768, 65535]
def u32s : List UInt32 := [0, 1, 70000, 2147483647, 2147483648, 4294967295]
def u64s : List UInt64 :=
  [0, 1, 5000000000, 9223372036854775807, 9223372036854775808,
   18446744073709551615]
def usizes : List USize := [0, 1, 5000000000, 18446744073709551615]
def i8s : List Int8 := [0, 1, -1, 127, -128, 100, -100]
def i16s : List Int16 := [0, 1, -1, 32767, -32768, 1000]
def i32s : List Int32 := [0, 1, -1, 2147483647, -2147483648, 123456]
-- (Big signed literals would be bignums before conversion.)
def i64min : Int64 := (1 : Int64) <<< 63
def isizemin : ISize := (1 : ISize) <<< 63
def i64s : List Int64 := [0, 1, -1, i64min - 1, i64min, 77777777777]
def isizes : List ISize := [0, 1, -1, isizemin - 1, isizemin]

def pairs (l : List α) : List (α × α) := l.flatMap fun a => l.map (a, ·)

def showOps [ToString α] [Add α] [Sub α] [Mul α] [Div α] [Mod α]
    [AndOp α] [OrOp α] [XorOp α] [ShiftLeft α] [ShiftRight α]
    [Complement α] [Neg α]
    [DecidableEq α] [LT α] [LE α] [∀ a b : α, Decidable (a < b)]
    [∀ a b : α, Decidable (a ≤ b)] (l : List α) : List String :=
  (pairs l).map (fun (a, b) =>
    s!"{a} {b}: {a + b} {a - b} {a * b} {a / b} {a % b} {a &&& b} \
      {a ||| b} {a ^^^ b} {a <<< b} {a >>> b} {decide (a = b)} \
      {decide (a < b)} {decide (a ≤ b)}") ++
  l.map (fun a => s!"{a}: {~~~a} {-a}")

def convs : List String :=
  u8s.map (fun a => s!"{a.toUInt16} {a.toUInt32} {a.toUInt64} {a.toUSize} \
    {a.log2} {a.toFloat} {a.toFloat32} {a.toNat}") ++
  u16s.map (fun a => s!"{a.toUInt8} {a.toUInt32} {a.toUInt64} {a.toUSize} \
    {a.log2} {a.toFloat}") ++
  u32s.map (fun a => s!"{a.toUInt8} {a.toUInt16} {a.toUInt64} {a.toUSize} \
    {a.log2} {a.toFloat}") ++
  u64s.map (fun a => s!"{a.toUInt8} {a.toUInt16} {a.toUInt32} {a.toUSize} \
    {a.log2} {a.toFloat} {a.toFloat32}") ++
  usizes.map (fun a => s!"{a.toUInt8} {a.toUInt16} {a.toUInt32} \
    {a.toUInt64} {a.log2} {a.toFloat}") ++
  i8s.map (fun a => s!"{a.toInt16} {a.toInt32} {a.toInt64} {a.toISize} \
    {a.toFloat} {a.abs} {a.toInt}") ++
  i16s.map (fun a => s!"{a.toInt8} {a.toInt32} {a.toInt64} {a.toISize} \
    {a.toFloat} {a.abs}") ++
  i32s.map (fun a => s!"{a.toInt8} {a.toInt16} {a.toInt64} {a.toISize} \
    {a.toFloat} {a.abs}") ++
  i64s.map (fun a => s!"{a.toInt8} {a.toInt16} {a.toInt32} {a.toISize} \
    {a.toFloat} {a.toFloat32} {a.abs}") ++
  isizes.map (fun a => s!"{a.toInt8} {a.toInt16} {a.toInt32} {a.toInt64} \
    {a.toFloat} {a.abs}") ++
  [true, false].map (fun b => s!"{b.toUInt8} {b.toUInt16} {b.toUInt32} \
    {b.toUInt64} {b.toUSize} {b.toInt8} {b.toInt16} {b.toInt32} \
    {b.toInt64} {b.toISize}")

def wide : List String :=
  (pairs u64s).map fun (a, b) =>
    s!"{UInt64.mulHi a b} {UInt64.mulMod a b 1000000007} \
      {UInt64.mulMod a b 0} {UInt64.mulMod a b 18446744073709551557} \
      {UInt64.divWide (a % 1000) b 7} {UInt64.divWide 3 a b}"

def results : List String :=
  showOps u8s ++ showOps u16s ++ showOps u32s ++ showOps u64s ++
  showOps usizes ++ showOps i8s ++ showOps i16s ++ showOps i32s ++
  showOps i64s ++ showOps isizes ++ convs ++ wide
