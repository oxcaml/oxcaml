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

/-! C functions that take more integer arguments than the eight that arm64
passes in registers. The others are on the stack. On macOS for arm64, an
argument on the stack occupies as many bytes as its C type has. The offset of
a `UInt8`, `UInt16`, `UInt32`, `Bool` or `Char` argument therefore depends on
its width, and on the widths of the arguments before it.

The parameters `r0` to `r7` of each function are the integers that are in
registers on arm64. The parameters `s0`, `s1`, ... are the integers on the
stack. `Float` and `Float32` arguments use other registers, eight of them.

The C functions are in `stack_args.c`. The result of each depends on every
argument and on its position.

This module uses no function of Lean's library that is compiled from Lean
code, so that a program can use it without that library. -/

/-! Arguments of one width: two, three and five of them on the stack. Each
function with five returns an integer of the same width. -/

@[extern "sa_u8_two"]
opaque u8Two (r0 r1 r2 r3 r4 r5 r6 r7 s0 s1 : UInt8) : UInt64

@[extern "sa_u8_three"]
opaque u8Three (r0 r1 r2 r3 r4 r5 r6 r7 s0 s1 s2 : UInt8) : UInt64

@[extern "sa_u8_five"]
opaque u8Five (r0 r1 r2 r3 r4 r5 r6 r7 s0 s1 s2 s3 s4 : UInt8) : UInt8

@[extern "sa_u16_two"]
opaque u16Two (r0 r1 r2 r3 r4 r5 r6 r7 s0 s1 : UInt16) : UInt64

@[extern "sa_u16_three"]
opaque u16Three (r0 r1 r2 r3 r4 r5 r6 r7 s0 s1 s2 : UInt16) : UInt64

@[extern "sa_u16_five"]
opaque u16Five (r0 r1 r2 r3 r4 r5 r6 r7 s0 s1 s2 s3 s4 : UInt16) : UInt16

@[extern "sa_u32_two"]
opaque u32Two (r0 r1 r2 r3 r4 r5 r6 r7 s0 s1 : UInt32) : UInt64

@[extern "sa_u32_three"]
opaque u32Three (r0 r1 r2 r3 r4 r5 r6 r7 s0 s1 s2 : UInt32) : UInt64

@[extern "sa_u32_five"]
opaque u32Five (r0 r1 r2 r3 r4 r5 r6 r7 s0 s1 s2 s3 s4 : UInt32) : UInt32

/-! Arguments of every integer type. Each `Nat` of these calls is small, and
is passed as a pointer whose value is twice the number, plus one. -/

@[extern "sa_mixed"]
opaque mixed (r0 : UInt8) (r1 : UInt16) (r2 : UInt32) (r3 : UInt64)
    (r4 : USize) (r5 : @& Nat) (r6 : Bool) (r7 : Char) (s0 : UInt8)
    (s1 : UInt64) (s2 : UInt16) (s3 : Bool) (s4 : @& Nat) (s5 : Char)
    (s6 : USize) (s7 : UInt8) (s8 : UInt16) (s9 : UInt32) : UInt64

/-! Narrow arguments that are adjacent on the stack. -/

@[extern "sa_packed"]
opaque packed (r0 r1 r2 r3 r4 r5 r6 r7 : UInt64) (s0 s1 : UInt8) (s2 : UInt16)
    (s3 : UInt32) (s4 : UInt8) (s5 : UInt16) (s6 : UInt8) (s7 : Bool)
    (s8 : Char) (s9 : UInt64) (s10 : UInt8) : UInt64

/-! A proof is not passed, so `r4` is the fifth integer argument. -/

@[extern "sa_proof"]
opaque withProof (r0 r1 r2 r3 : UInt32) (_ : r0 = r0) (r4 r5 r6 r7 : UInt32)
    (s0 : UInt8) (s1 : UInt32) : UInt64

/-! Floating-point arguments before the integers, between those on the stack
and after them. `floatsBetween` has twelve floating-point arguments, the
last four of which are on the stack. -/

@[extern "sa_floats_before"]
opaque floatsBefore (d0 : Float) (f1 : Float32) (d2 : Float) (f3 : Float32)
    (r0 r1 r2 r3 r4 r5 r6 r7 : UInt8) (s0 : UInt8) (s1 : UInt16)
    (s2 : UInt32) : UInt64

@[extern "sa_floats_between"]
opaque floatsBetween (d0 : Float) (f1 : Float32) (d2 : Float) (f3 : Float32)
    (d4 : Float) (f5 : Float32) (d6 : Float) (f7 : Float32)
    (r0 r1 r2 r3 r4 r5 r6 r7 : UInt16) (s0 : UInt8) (f8 : Float32)
    (s1 : UInt8) (d9 : Float) (s2 : UInt16) (f10 : Float32) (s3 : UInt32)
    (f11 : Float32) (s4 : UInt8) : UInt64

@[extern "sa_floats_after"]
opaque floatsAfter (r0 r1 r2 r3 r4 r5 r6 r7 : UInt32) (s0 : UInt16)
    (s1 : UInt8) (d0 : Float) (f1 : Float32) (s2 : UInt8) (d2 : Float)
    (s3 : UInt32) : UInt64

/-- A quarter of `n`, as a `Float`. The value of a floating-point literal is
computed by a function of Lean's library that is compiled from Lean code. -/
private def quarter (n : UInt8) : Float := n.toFloat / (4 : UInt8).toFloat

/-- A quarter of `n`, as a `Float32`. -/
private def quarter32 (n : UInt8) : Float32 :=
  n.toFloat32 / (4 : UInt8).toFloat32

/-- The result of call number `case` with literal arguments. Many of the
narrow arguments have the top bit of their width set. Calls 15 to 18 pass one
narrow value more than once on the stack. -/
@[noinline] def literal (case : UInt32) : UInt64 :=
  match case with
  | 0 => u8Two 200 1 202 3 204 5 206 7 208 209
  | 1 => u8Three 200 1 202 3 204 5 206 7 208 9 210
  | 2 => (u8Five 200 1 202 3 204 5 206 7 208 9 210 211 12).toUInt64
  | 3 => u16Two 60000 1 60002 3 60004 5 60006 7 60008 60009
  | 4 => u16Three 60000 1 60002 3 60004 5 60006 7 60008 9 60010
  | 5 =>
    (u16Five 60000 1 60002 3 60004 5 60006 7 60008 9 60010 60011
      12).toUInt64
  | 6 =>
    u32Two 4000000000 1 4000000002 3 4000000004 5 4000000006 7 4000000008
      4000000009
  | 7 =>
    u32Three 4000000000 1 4000000002 3 4000000004 5 4000000006 7 4000000008
      9 4000000010
  | 8 =>
    (u32Five 4000000000 1 4000000002 3 4000000004 5 4000000006 7 4000000008
      9 4000000010 4000000011 12).toUInt64
  | 9 =>
    mixed 200 60001 4000000002 18000000000000000003 4 5 true 'λ' 208
      18000000000000000009 60010 true 12 'z' 14 215 60016 4000000017
  | 10 =>
    packed 1 2 3 4 5 6 7 18000000000000000008 200 201 60002 4000000003 204
      60005 206 true 'λ' 18000000000000000009 210
  | 11 => withProof 4000000000 1 2 3 rfl 4 5 6 7 208 4000000009
  | 12 =>
    floatsBefore (quarter 6) (-quarter32 9) (quarter 13) (quarter32 18) 200 1
      202 3 204 5 206 7 208 60009 4000000010
  | 13 =>
    floatsBetween (quarter 6) (-quarter32 9) (quarter 13) (quarter32 18)
      (-quarter 23) (quarter32 26) (quarter 29) (quarter32 34) 60000 1 60002
      3 60004 5 60006 7 208 (quarter32 38) 210 (-quarter 41) 60012
      (quarter32 46) 4000000014 (quarter32 51) 216
  | 14 =>
    floatsAfter 4000000000 1 4000000002 3 4000000004 5 4000000006 7 60008
      209 (quarter 6) (-quarter32 9) 212 (quarter 13) 4000000014
  | 15 => u8Two 200 1 202 3 204 5 206 7 208 208
  | 16 => u16Three 60000 1 60002 3 60004 5 60006 7 60008 60008 60008
  | 17 =>
    u32Two 4000000000 1 4000000002 3 4000000004 5 4000000006 7 4000000008
      4000000008
  | 18 =>
    packed 1 2 3 4 5 6 7 18000000000000000008 200 200 60002 4000000003 200
      60002 200 true 'λ' 18000000000000000009 200
  | _ => 0

/-- The result of call number `case` with arguments that are computed from
`seed`. With a `seed` of 0, the arguments are those of `literal`. -/
@[noinline] def computed (case : UInt32) (seed : UInt64) : UInt64 :=
  let a := seed.toUInt8
  let b := seed.toUInt16
  let c := seed.toUInt32
  let n := a.toNat
  let t := a < 128
  match case with
  | 0 =>
    u8Two (a + 200) (a + 1) (a + 202) (a + 3) (a + 204) (a + 5) (a + 206)
      (a + 7) (a + 208) (a + 209)
  | 1 =>
    u8Three (a + 200) (a + 1) (a + 202) (a + 3) (a + 204) (a + 5) (a + 206)
      (a + 7) (a + 208) (a + 9) (a + 210)
  | 2 =>
    (u8Five (a + 200) (a + 1) (a + 202) (a + 3) (a + 204) (a + 5) (a + 206)
      (a + 7) (a + 208) (a + 9) (a + 210) (a + 211) (a + 12)).toUInt64
  | 3 =>
    u16Two (b + 60000) (b + 1) (b + 60002) (b + 3) (b + 60004) (b + 5)
      (b + 60006) (b + 7) (b + 60008) (b + 60009)
  | 4 =>
    u16Three (b + 60000) (b + 1) (b + 60002) (b + 3) (b + 60004) (b + 5)
      (b + 60006) (b + 7) (b + 60008) (b + 9) (b + 60010)
  | 5 =>
    (u16Five (b + 60000) (b + 1) (b + 60002) (b + 3) (b + 60004) (b + 5)
      (b + 60006) (b + 7) (b + 60008) (b + 9) (b + 60010) (b + 60011)
      (b + 12)).toUInt64
  | 6 =>
    u32Two (c + 4000000000) (c + 1) (c + 4000000002) (c + 3)
      (c + 4000000004) (c + 5) (c + 4000000006) (c + 7) (c + 4000000008)
      (c + 4000000009)
  | 7 =>
    u32Three (c + 4000000000) (c + 1) (c + 4000000002) (c + 3)
      (c + 4000000004) (c + 5) (c + 4000000006) (c + 7) (c + 4000000008)
      (c + 9) (c + 4000000010)
  | 8 =>
    (u32Five (c + 4000000000) (c + 1) (c + 4000000002) (c + 3)
      (c + 4000000004) (c + 5) (c + 4000000006) (c + 7) (c + 4000000008)
      (c + 9) (c + 4000000010) (c + 4000000011) (c + 12)).toUInt64
  | 9 =>
    mixed (a + 200) (b + 60001) (c + 4000000002)
      (seed + 18000000000000000003) (seed.toUSize + 4) (n + 5) t 'λ'
      (a + 208) (seed + 18000000000000000009) (b + 60010) t (n + 12) 'z'
      (seed.toUSize + 14) (a + 215) (b + 60016) (c + 4000000017)
  | 10 =>
    packed (seed + 1) (seed + 2) (seed + 3) (seed + 4) (seed + 5) (seed + 6)
      (seed + 7) (seed + 18000000000000000008) (a + 200) (a + 201)
      (b + 60002) (c + 4000000003) (a + 204) (b + 60005) (a + 206) t 'λ'
      (seed + 18000000000000000009) (a + 210)
  | 11 =>
    withProof (c + 4000000000) (c + 1) (c + 2) (c + 3) rfl (c + 4) (c + 5)
      (c + 6) (c + 7) (a + 208) (c + 4000000009)
  | 12 =>
    floatsBefore (quarter (a + 6)) (-quarter32 (a + 9)) (quarter (a + 13))
      (quarter32 (a + 18)) (a + 200) (a + 1) (a + 202) (a + 3) (a + 204)
      (a + 5) (a + 206) (a + 7) (a + 208) (b + 60009) (c + 4000000010)
  | 13 =>
    floatsBetween (quarter (a + 6)) (-quarter32 (a + 9)) (quarter (a + 13))
      (quarter32 (a + 18)) (-quarter (a + 23)) (quarter32 (a + 26))
      (quarter (a + 29)) (quarter32 (a + 34)) (b + 60000) (b + 1)
      (b + 60002) (b + 3) (b + 60004) (b + 5) (b + 60006) (b + 7) (a + 208)
      (quarter32 (a + 38)) (a + 210) (-quarter (a + 41)) (b + 60012)
      (quarter32 (a + 46)) (c + 4000000014) (quarter32 (a + 51)) (a + 216)
  | 14 =>
    floatsAfter (c + 4000000000) (c + 1) (c + 4000000002) (c + 3)
      (c + 4000000004) (c + 5) (c + 4000000006) (c + 7) (b + 60008)
      (a + 209) (quarter (a + 6)) (-quarter32 (a + 9)) (a + 212)
      (quarter (a + 13)) (c + 4000000014)
  | 15 =>
    u8Two (a + 200) (a + 1) (a + 202) (a + 3) (a + 204) (a + 5) (a + 206)
      (a + 7) (a + 208) (a + 208)
  | 16 =>
    u16Three (b + 60000) (b + 1) (b + 60002) (b + 3) (b + 60004) (b + 5)
      (b + 60006) (b + 7) (b + 60008) (b + 60008) (b + 60008)
  | 17 =>
    u32Two (c + 4000000000) (c + 1) (c + 4000000002) (c + 3)
      (c + 4000000004) (c + 5) (c + 4000000006) (c + 7) (c + 4000000008)
      (c + 4000000008)
  | 18 =>
    packed (seed + 1) (seed + 2) (seed + 3) (seed + 4) (seed + 5) (seed + 6)
      (seed + 7) (seed + 18000000000000000008) (a + 200) (a + 200)
      (b + 60002) (c + 4000000003) (a + 200) (b + 60002) (a + 200) t 'λ'
      (seed + 18000000000000000009) (a + 200)
  | _ => 0
