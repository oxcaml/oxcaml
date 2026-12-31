/******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************/

/* The C functions of Stackargs.lean. The types of the parameters are those
   that Lean's C code declares for an external function: uint8_t for UInt8
   and Bool, uint16_t for UInt16, uint32_t for UInt32 and Char, uint64_t for
   UInt64, size_t for USize, a pointer for Nat, double for Float and float
   for Float32.

   The parameters r0 to r7 of each function are the integers that are in
   registers on arm64. The parameters s0, s1, ... are the integers on the
   stack. */

#include <stddef.h>
#include <stdint.h>
#include <string.h>

/* The result of a function is computed from each argument in turn, so that
   it depends on every argument and on its position. */
static uint64_t mix(uint64_t acc, uint64_t x)
{
  return acc * 1000003u + x;
}

static uint64_t bits_of_double(double x)
{
  uint64_t bits;
  memcpy(&bits, &x, sizeof bits);
  return bits;
}

static uint32_t bits_of_float(float x)
{
  uint32_t bits;
  memcpy(&bits, &x, sizeof bits);
  return bits;
}

static const uint8_t table[16] = {11, 48, 85, 122, 159, 196, 233, 14,
                                  51, 88, 125, 162, 199, 236, 17, 54};

/* The step for an argument of each type. A C compiler may assume that the
   caller extended a uint8_t or uint16_t argument to 32 bits. The steps for
   these types index a table with the top four bits of the argument, and
   compare the argument with a constant. If the argument is not extended,
   code that relies on the extension reads outside the table or compares
   wrongly. */
#define U8(acc, x) mix(mix(acc, x), table[(x) >> 4] + ((x) > 100))
#define U16(acc, x) mix(mix(acc, x), table[(x) >> 12] + ((x) > 50000))
#define U32(acc, x) mix(acc, x)
#define U64(acc, x) mix(acc, x)
#define NAT(acc, x) mix(acc, (uintptr_t)(x) >> 1)
#define F64(acc, x) mix(acc, bits_of_double(x))
#define F32(acc, x) mix(acc, bits_of_float(x))

/* Applies STEP to the eight integer arguments that are in registers. */
#define REGISTERS(STEP, acc)                                                  \
  acc = STEP(acc, r0); acc = STEP(acc, r1); acc = STEP(acc, r2);              \
  acc = STEP(acc, r3); acc = STEP(acc, r4); acc = STEP(acc, r5);              \
  acc = STEP(acc, r6); acc = STEP(acc, r7)

/* Integers of one width. The functions with five integers on the stack
   return an integer of the same width, which depends on the low bits and on
   the top bits of the result. */

uint64_t sa_u8_two(uint8_t r0, uint8_t r1, uint8_t r2, uint8_t r3, uint8_t r4,
                   uint8_t r5, uint8_t r6, uint8_t r7, uint8_t s0, uint8_t s1)
{
  uint64_t acc = 1;
  REGISTERS(U8, acc);
  acc = U8(acc, s0); acc = U8(acc, s1);
  return acc;
}

uint64_t sa_u8_three(uint8_t r0, uint8_t r1, uint8_t r2, uint8_t r3,
                     uint8_t r4, uint8_t r5, uint8_t r6, uint8_t r7,
                     uint8_t s0, uint8_t s1, uint8_t s2)
{
  uint64_t acc = 2;
  REGISTERS(U8, acc);
  acc = U8(acc, s0); acc = U8(acc, s1); acc = U8(acc, s2);
  return acc;
}

uint8_t sa_u8_five(uint8_t r0, uint8_t r1, uint8_t r2, uint8_t r3, uint8_t r4,
                   uint8_t r5, uint8_t r6, uint8_t r7, uint8_t s0, uint8_t s1,
                   uint8_t s2, uint8_t s3, uint8_t s4)
{
  uint64_t acc = 3;
  REGISTERS(U8, acc);
  acc = U8(acc, s0); acc = U8(acc, s1); acc = U8(acc, s2);
  acc = U8(acc, s3); acc = U8(acc, s4);
  return (uint8_t)(acc ^ (acc >> 56));
}

uint64_t sa_u16_two(uint16_t r0, uint16_t r1, uint16_t r2, uint16_t r3,
                    uint16_t r4, uint16_t r5, uint16_t r6, uint16_t r7,
                    uint16_t s0, uint16_t s1)
{
  uint64_t acc = 4;
  REGISTERS(U16, acc);
  acc = U16(acc, s0); acc = U16(acc, s1);
  return acc;
}

uint64_t sa_u16_three(uint16_t r0, uint16_t r1, uint16_t r2, uint16_t r3,
                      uint16_t r4, uint16_t r5, uint16_t r6, uint16_t r7,
                      uint16_t s0, uint16_t s1, uint16_t s2)
{
  uint64_t acc = 5;
  REGISTERS(U16, acc);
  acc = U16(acc, s0); acc = U16(acc, s1); acc = U16(acc, s2);
  return acc;
}

uint16_t sa_u16_five(uint16_t r0, uint16_t r1, uint16_t r2, uint16_t r3,
                     uint16_t r4, uint16_t r5, uint16_t r6, uint16_t r7,
                     uint16_t s0, uint16_t s1, uint16_t s2, uint16_t s3,
                     uint16_t s4)
{
  uint64_t acc = 6;
  REGISTERS(U16, acc);
  acc = U16(acc, s0); acc = U16(acc, s1); acc = U16(acc, s2);
  acc = U16(acc, s3); acc = U16(acc, s4);
  return (uint16_t)(acc ^ (acc >> 48));
}

uint64_t sa_u32_two(uint32_t r0, uint32_t r1, uint32_t r2, uint32_t r3,
                    uint32_t r4, uint32_t r5, uint32_t r6, uint32_t r7,
                    uint32_t s0, uint32_t s1)
{
  uint64_t acc = 7;
  REGISTERS(U32, acc);
  acc = U32(acc, s0); acc = U32(acc, s1);
  return acc;
}

uint64_t sa_u32_three(uint32_t r0, uint32_t r1, uint32_t r2, uint32_t r3,
                      uint32_t r4, uint32_t r5, uint32_t r6, uint32_t r7,
                      uint32_t s0, uint32_t s1, uint32_t s2)
{
  uint64_t acc = 8;
  REGISTERS(U32, acc);
  acc = U32(acc, s0); acc = U32(acc, s1); acc = U32(acc, s2);
  return acc;
}

uint32_t sa_u32_five(uint32_t r0, uint32_t r1, uint32_t r2, uint32_t r3,
                     uint32_t r4, uint32_t r5, uint32_t r6, uint32_t r7,
                     uint32_t s0, uint32_t s1, uint32_t s2, uint32_t s3,
                     uint32_t s4)
{
  uint64_t acc = 9;
  REGISTERS(U32, acc);
  acc = U32(acc, s0); acc = U32(acc, s1); acc = U32(acc, s2);
  acc = U32(acc, s3); acc = U32(acc, s4);
  return (uint32_t)(acc ^ (acc >> 32));
}

/* Integers of every type. */

uint64_t sa_mixed(uint8_t r0, uint16_t r1, uint32_t r2, uint64_t r3, size_t r4,
                  void *r5, uint8_t r6, uint32_t r7, uint8_t s0, uint64_t s1,
                  uint16_t s2, uint8_t s3, void *s4, uint32_t s5, size_t s6,
                  uint8_t s7, uint16_t s8, uint32_t s9)
{
  uint64_t acc = 10;
  acc = U8(acc, r0); acc = U16(acc, r1); acc = U32(acc, r2);
  acc = U64(acc, r3); acc = U64(acc, r4); acc = NAT(acc, r5);
  acc = U8(acc, r6); acc = U32(acc, r7);
  acc = U8(acc, s0); acc = U64(acc, s1); acc = U16(acc, s2);
  acc = U8(acc, s3); acc = NAT(acc, s4); acc = U32(acc, s5);
  acc = U64(acc, s6); acc = U8(acc, s7); acc = U16(acc, s8);
  acc = U32(acc, s9);
  return acc;
}

/* Narrow integers that are adjacent on the stack. */

uint64_t sa_packed(uint64_t r0, uint64_t r1, uint64_t r2, uint64_t r3,
                   uint64_t r4, uint64_t r5, uint64_t r6, uint64_t r7,
                   uint8_t s0, uint8_t s1, uint16_t s2, uint32_t s3,
                   uint8_t s4, uint16_t s5, uint8_t s6, uint8_t s7,
                   uint32_t s8, uint64_t s9, uint8_t s10)
{
  uint64_t acc = 11;
  REGISTERS(U64, acc);
  acc = U8(acc, s0); acc = U8(acc, s1); acc = U16(acc, s2);
  acc = U32(acc, s3); acc = U8(acc, s4); acc = U16(acc, s5);
  acc = U8(acc, s6); acc = U8(acc, s7); acc = U32(acc, s8);
  acc = U64(acc, s9); acc = U8(acc, s10);
  return acc;
}

/* The proof that the Lean declaration takes after r3 is not passed. */

uint64_t sa_proof(uint32_t r0, uint32_t r1, uint32_t r2, uint32_t r3,
                  uint32_t r4, uint32_t r5, uint32_t r6, uint32_t r7,
                  uint8_t s0, uint32_t s1)
{
  uint64_t acc = 12;
  REGISTERS(U32, acc);
  acc = U8(acc, s0); acc = U32(acc, s1);
  return acc;
}

/* Floating-point arguments before the integers, between those on the stack
   and after them. */

uint64_t sa_floats_before(double d0, float f1, double d2, float f3,
                          uint8_t r0, uint8_t r1, uint8_t r2, uint8_t r3,
                          uint8_t r4, uint8_t r5, uint8_t r6, uint8_t r7,
                          uint8_t s0, uint16_t s1, uint32_t s2)
{
  uint64_t acc = 13;
  acc = F64(acc, d0); acc = F32(acc, f1); acc = F64(acc, d2);
  acc = F32(acc, f3);
  REGISTERS(U8, acc);
  acc = U8(acc, s0); acc = U16(acc, s1); acc = U32(acc, s2);
  return acc;
}

uint64_t sa_floats_between(double d0, float f1, double d2, float f3,
                           double d4, float f5, double d6, float f7,
                           uint16_t r0, uint16_t r1, uint16_t r2, uint16_t r3,
                           uint16_t r4, uint16_t r5, uint16_t r6, uint16_t r7,
                           uint8_t s0, float f8, uint8_t s1, double d9,
                           uint16_t s2, float f10, uint32_t s3, float f11,
                           uint8_t s4)
{
  uint64_t acc = 14;
  acc = F64(acc, d0); acc = F32(acc, f1); acc = F64(acc, d2);
  acc = F32(acc, f3); acc = F64(acc, d4); acc = F32(acc, f5);
  acc = F64(acc, d6); acc = F32(acc, f7);
  REGISTERS(U16, acc);
  acc = U8(acc, s0); acc = F32(acc, f8); acc = U8(acc, s1);
  acc = F64(acc, d9); acc = U16(acc, s2); acc = F32(acc, f10);
  acc = U32(acc, s3); acc = F32(acc, f11); acc = U8(acc, s4);
  return acc;
}

uint64_t sa_floats_after(uint32_t r0, uint32_t r1, uint32_t r2, uint32_t r3,
                         uint32_t r4, uint32_t r5, uint32_t r6, uint32_t r7,
                         uint16_t s0, uint8_t s1, double d0, float f1,
                         uint8_t s2, double d2, uint32_t s3)
{
  uint64_t acc = 15;
  REGISTERS(U32, acc);
  acc = U16(acc, s0); acc = U8(acc, s1); acc = F64(acc, d0);
  acc = F32(acc, f1); acc = U8(acc, s2); acc = F64(acc, d2);
  acc = U32(acc, s3);
  return acc;
}
