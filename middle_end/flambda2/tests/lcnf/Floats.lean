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

/-! Floats and 32-bit floats: arithmetic, comparisons, the mathematical
functions, bit patterns and conversions. -/

def nan : Float := 0 / 0
def inf : Float := 1 / 0

def fs : List Float :=
  [0, -0.0, 1, -1.5, 2.5, 3.75, 1e10, -1e-10, 123456.789, 1e300, nan, inf,
   -inf, 255.9, 256, -128.5, -129, 65535.5, 4294967296, 1e19, 2e19, -1e19]

def f32s : List Float32 := fs.map Float.toFloat32

def showF (x : Float) : List String :=
  [toString x, toString x.toBits, toString (Float.ofBits x.toBits),
   toString x.isNaN, toString x.isInf, toString x.isFinite,
   toString x.toUInt8, toString x.toUInt16, toString x.toUInt32,
   toString x.toUInt64, toString x.toUSize, toString x.toInt8,
   toString x.toInt16, toString x.toInt32, toString x.toInt64,
   toString x.toISize, toString x.frExp, toString (x.scaleB 3),
   toString (x.scaleB (-1080)), toString (x.scaleB 5000), toString (-x),
   toString x.toFloat32, toString x.abs, toString x.floor, toString x.ceil,
   toString x.round, toString x.sqrt, toString x.cbrt, toString x.exp,
   toString x.exp2, toString x.log, toString x.log2, toString x.log10,
   toString x.log1p, toString x.sin, toString x.cos, toString x.tan,
   toString x.asin, toString x.acos, toString x.atan, toString x.sinh,
   toString x.cosh, toString x.tanh, toString x.asinh, toString x.acosh,
   toString x.atanh]

def showF32 (x : Float32) : List String :=
  [toString x, toString x.toBits, toString (Float32.ofBits x.toBits),
   toString x.isNaN, toString x.isInf, toString x.isFinite,
   toString x.toUInt8, toString x.toUInt16, toString x.toUInt32,
   toString x.toUInt64, toString x.toInt8, toString x.toInt16,
   toString x.toInt32, toString x.toInt64, toString x.toISize,
   toString x.toUSize, toString x.frExp, toString (x.scaleB 3),
   toString (-x), toString x.toFloat, toString x.abs, toString x.floor,
   toString x.ceil, toString x.round, toString x.sqrt, toString x.cbrt,
   toString x.exp, toString x.exp2, toString x.log, toString x.log2,
   toString x.log10, toString x.log1p, toString x.sin, toString x.cos,
   toString x.tan, toString x.asin, toString x.acos, toString x.atan,
   toString x.sinh, toString x.cosh, toString x.tanh, toString x.asinh,
   toString x.acosh, toString x.atanh]

def small : List Float := [0, -0.0, 1, -1.5, nan, inf, -inf, 2.5]

def pairsF : List String :=
  (small.flatMap fun a => small.map (a, ·)).map fun (a, b) =>
    s!"{a + b} {a - b} {a * b} {a / b} {a == b} {decide (a < b)} \
      {decide (a ≤ b)} {a.pow b} {Float.atan2 a b} {a.minimum b} \
      {a.maximum b} {a.minimumNumber b} {a.maximumNumber b} \
      {Float.fma a b 1}"

def pairsF32 : List String :=
  let small := small.map Float.toFloat32
  (small.flatMap fun a => small.map (a, ·)).map fun (a, b) =>
    s!"{a + b} {a - b} {a * b} {a / b} {a == b} {decide (a < b)} \
      {decide (a ≤ b)} {a.pow b} {Float32.atan2 a b} {a.minimum b} \
      {a.maximum b} {a.minimumNumber b} {a.maximumNumber b} \
      {Float32.fma a b 1}"

def conv : List String :=
  [toString (UInt64.toFloat 18446744073709551615),
   toString (UInt64.toFloat 9007199254740993),
   toString (UInt64.toFloat32 18446744073709551615),
   toString ((0 : UInt64) - 1).toFloat32,
   toString ((1 : UInt64) <<< 63).toFloat,
   toString (((1 : Int64) <<< 63)).toFloat,
   toString (((1 : Int64) <<< 63)).toFloat32,
   toString ((-3 : Int8).toFloat), toString ((-3 : Int16).toFloat32),
   toString ((-3 : Int32).toFloat), toString ((-3 : ISize).toFloat32),
   toString ((16777217 : UInt32).toFloat32),
   toString ((0 : USize) - 1).toFloat, toString ((0 : USize) - 1).toFloat32,
   toString (Float.ofScientific 12345 true 2),
   toString (Float.ofNat 1000000), toString (Float.ofInt (-42)),
   toString (2.0 : Float32), toString ((1 : Float32) / 3)]

def results : List String :=
  fs.flatMap showF ++ f32s.flatMap showF32 ++ pairsF ++ pairsF32 ++ conv
