(******************************************************************************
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
 ******************************************************************************)

(** Natural numbers and integers for the Lean runtime. This module is included
    in [Lean_runtime], which describes how the functions named [lean_...] are
    called. The other functions are used by the rest of the runtime. *)

(** Boxing and unboxing of numbers, for the rest of the runtime. *)

(** An [int] as an [int#]. *)
external untag : int -> int# = "%untag_int"

(** An [int#] as an [int]. *)
external tag : int# -> int = "%tag_int"

(** An [int64_u] as a boxed [int64]. *)
external box_int64 : int64_u -> int64 = "%box_int64"

(** A boxed [int64] as an [int64_u]. *)
external unbox_int64 : int64 -> int64_u = "%unbox_int64"

(** A [nativeint_u] as a boxed [nativeint]. *)
external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"

(** A boxed [nativeint] as a [nativeint_u]. *)
external unbox_nativeint : nativeint -> nativeint_u = "%unbox_nativeint"

(** A Lean [Nat]. A number that fits in an OxCaml [int] is represented as that
    immediate. Any other number is a block whose layout is private to this
    module. *)
type nat

(** A Lean [Int], represented in the same way as a [nat]. *)
type lean_int

(** Whether the natural number is an immediate. *)
val is_small : nat -> bool @@ portable

(** Whether the integer is an immediate. *)
val int_is_small : lean_int -> bool

(** Whether an [Int] is negative. *)
val int_is_neg : lean_int -> bool

(** The number of bits of a non-negative [int] up to and including its highest
    set bit. Zero for zero. *)
val bit_length : int -> int

(** Whether a natural number is zero. *)
val is_zero : nat -> bool

(** The sum of two natural numbers: [Nat.add]. *)
val lean_nat_add : nat -> nat -> nat

(** A natural number plus one: [Nat.succ]. [Nat.succ] has no [@[extern]]
    attribute but corresponds to Lean's [lean_nat_succ]. *)
val lean_nat_succ : nat -> nat

(** The difference of two natural numbers, or zero if the second is greater:
    [Nat.sub]. *)
val lean_nat_sub : nat -> nat -> nat

(** A natural number minus one, or zero for zero: [Nat.pred]. *)
val lean_nat_pred : nat -> nat

(** The product of two natural numbers: [Nat.mul]. *)
val lean_nat_mul : nat -> nat -> nat

(** The quotient of two natural numbers, rounded down, or zero if the divisor is
    zero: [Nat.div]. *)
val lean_nat_div : nat -> nat -> nat

(** The quotient of two natural numbers where the first is a multiple of the
    second: [Nat.divExact]. Computed in the same way as [lean_nat_div]. *)
val lean_nat_div_exact : nat -> nat -> nat

(** The remainder of the division of two natural numbers, or the dividend if the
    divisor is zero: [Nat.mod]. *)
val lean_nat_mod : nat -> nat -> nat

(** Whether two natural numbers are equal: [Nat.decEq] and [Nat.beq]. *)
val lean_nat_dec_eq : nat -> nat -> int#

(** Whether one natural number is less than another: [Nat.decLt]. *)
val lean_nat_dec_lt : nat -> nat -> int#

(** Whether one natural number is at most another: [Nat.decLe] and [Nat.ble]. *)
val lean_nat_dec_le : nat -> nat -> int#

(** The bitwise and of two natural numbers: [Nat.land]. *)
val lean_nat_land : nat -> nat -> nat

(** The bitwise or of two natural numbers: [Nat.lor]. *)
val lean_nat_lor : nat -> nat -> nat

(** The bitwise exclusive or of two natural numbers: [Nat.xor]. *)
val lean_nat_lxor : nat -> nat -> nat

(** The first natural number shifted left by the second: [Nat.shiftLeft].
    Shifting a number other than zero by more than [2^32 - 1] bits causes an
    internal panic. *)
val lean_nat_shiftl : nat -> nat -> nat

(** The first natural number shifted right by the second: [Nat.shiftRight]. *)
val lean_nat_shiftr : nat -> nat -> nat

(** The first natural number to the power of the second: [Nat.pow]. An exponent
    above [2^32 - 1] causes an internal panic unless the base is zero or one. *)
val lean_nat_pow : nat -> nat -> nat

(** The first natural number to the power of the second, modulo the third, or
    the unreduced power if the modulus is zero: [Nat.powMod]. *)
val lean_nat_powmod : nat -> nat -> nat -> nat

(** The greatest common divisor of two natural numbers: [Nat.gcd]. *)
val lean_nat_gcd : nat -> nat -> nat

(** The position of the highest set bit of a natural number, or zero for zero:
    [Nat.log2]. *)
val lean_nat_log2 : nat -> nat

(** The number of trailing zero bits of a natural number, or zero for zero:
    [Nat.trailingZeros]. *)
val lean_nat_trailing_zeros : nat -> nat

(** The hash of a natural number: [Lean.Literal.natHash]. *)
val lean_nat_hash : nat -> int64_u

(** The decimal digits of a natural number, small or big: [Nat.bigToDecimal]. *)
val lean_nat_big_to_decimal : nat -> string

(** The [Nat] denoted by a string of decimal digits, or [None] if the string is
    empty or contains any other character. *)
val nat_of_decimal : string -> nat option

(** The natural number denoted by the decimal digits of a string between two
    byte offsets, ignoring underscores. The characters between the offsets must
    be digits and underscores, with at least one digit. *)
val nat_of_digits : string -> int -> int -> nat

(** The natural number denoted by a string of decimal digits, as computed by
    Lean's [lean_cstr_to_nat]. The compiler uses this function for [Nat]
    literals that are not immediates. Other strings cause an internal panic. *)
val oxcaml_cstr_to_nat : string -> nat

(** A natural number as an integer: [Int.ofNat]. *)
val lean_nat_to_int : nat -> lean_int

(** [-(n + 1)] for a natural number [n]: [Int.negSucc]. *)
val lean_int_neg_succ_of_nat : nat -> lean_int

(** The negation of an integer: [Int.neg]. *)
val lean_int_neg : lean_int -> lean_int

(** The sum of two integers: [Int.add]. *)
val lean_int_add : lean_int -> lean_int -> lean_int

(** The difference of two integers: [Int.sub]. *)
val lean_int_sub : lean_int -> lean_int -> lean_int

(** The product of two integers: [Int.mul]. *)
val lean_int_mul : lean_int -> lean_int -> lean_int

(** The quotient of two integers, rounded towards zero, or zero if the divisor
    is zero: [Int.tdiv]. *)
val lean_int_div : lean_int -> lean_int -> lean_int

(** The quotient of two integers where the first is a multiple of the second:
    [Int.divExact]. Computed in the same way as [lean_int_div]. *)
val lean_int_div_exact : lean_int -> lean_int -> lean_int

(** The remainder of the truncated division of two integers, or the dividend if
    the divisor is zero: [Int.tmod]. The result has the sign of the dividend. *)
val lean_int_mod : lean_int -> lean_int -> lean_int

(** The Euclidean quotient of two integers, whose remainder is never negative,
    or zero if the divisor is zero: [Int.ediv]. *)
val lean_int_ediv : lean_int -> lean_int -> lean_int

(** The Euclidean remainder of two integers, which is never negative, or the
    dividend if the divisor is zero: [Int.emod]. *)
val lean_int_emod : lean_int -> lean_int -> lean_int

(** Whether two integers are equal: [Int.decEq]. *)
val lean_int_dec_eq : lean_int -> lean_int -> int#

(** Whether one integer is less than another: [Int.decLt]. *)
val lean_int_dec_lt : lean_int -> lean_int -> int#

(** Whether one integer is at most another: [Int.decLe]. *)
val lean_int_dec_le : lean_int -> lean_int -> int#

(** Whether an integer is non-negative: [Int.decNonneg]. *)
val lean_int_dec_nonneg : lean_int -> int#

(** The absolute value of an integer, as a natural number: [Int.natAbs]. *)
val lean_nat_abs : lean_int -> nat

(** An integer as a natural number, or zero if it is negative. Lean's
    [lean_int_to_nat] requires an integer that is not negative, and no Lean
    declaration names it. *)
val lean_int_to_nat : lean_int -> nat

(** The number of trailing zero bits of an integer, or zero for zero:
    [Int.trailingZeros]. *)
val lean_int_trailing_zeros : lean_int -> nat

(** The decimal form of an integer, small or big, with a leading [-] if it is
    negative. No [@[extern]] declaration in Lean names this function. *)
val lean_int_big_to_decimal : lean_int -> string

(** As [nat_of_decimal], for an [Int]. The digits may be preceded by [-]. *)
val int_of_decimal : string -> lean_int option

(** The integer denoted by a string of decimal digits with an optional leading
    [-], as computed by Lean's [lean_cstr_to_int]. Any other string causes an
    internal panic. *)
val lean_cstr_to_int : string -> lean_int

(** The low 8 bits of a natural number, as a [UInt8]: [UInt8.ofNat] and
    [UInt8.ofNatLT]. *)
val lean_uint8_of_nat : nat -> int#

(** The low 16 bits of a natural number, as a [UInt16]: [UInt16.ofNat] and
    [UInt16.ofNatLT]. *)
val lean_uint16_of_nat : nat -> int#

(** The low 32 bits of a natural number, as a [UInt32]: [UInt32.ofNat] and
    [UInt32.ofNatLT]. *)
val lean_uint32_of_nat : nat -> int#

(** The low 64 bits of a natural number, as a [UInt64]: [UInt64.ofNat] and
    [UInt64.ofNatLT]. *)
val lean_uint64_of_nat : nat -> int64_u

(** The low 64 bits of a natural number, as a [USize]: [USize.ofNat] and
    [USize.ofNatLT]. *)
val lean_usize_of_nat : nat -> nativeint_u

(** A [UInt8] from a [BitVec 8], which at run time is a natural number below
    [2^8]: [UInt8.ofBitVec]. *)
val lean_uint8_of_nat_mk : nat -> int#

(** A [UInt16] from a [BitVec 16], which at run time is a natural number below
    [2^16]: [UInt16.ofBitVec]. *)
val lean_uint16_of_nat_mk : nat -> int#

(** A [UInt32] from a [BitVec 32], which at run time is a natural number below
    [2^32]: [UInt32.ofBitVec]. *)
val lean_uint32_of_nat_mk : nat -> int#

(** A [UInt64] from a [BitVec 64], which at run time is a natural number below
    [2^64]: [UInt64.ofBitVec]. *)
val lean_uint64_of_nat_mk : nat -> int64_u

(** A [USize] from a [BitVec 64], which at run time is a natural number below
    [2^64]: [USize.ofBitVec]. *)
val lean_usize_of_nat_mk : nat -> nativeint_u

(** The low 8 bits of a natural number, as an [Int8]: [Int8.ofNat]. *)
val lean_int8_of_nat : nat -> int#

(** The low 16 bits of a natural number, as an [Int16]: [Int16.ofNat]. *)
val lean_int16_of_nat : nat -> int#

(** The low 32 bits of a natural number, as an [Int32]: [Int32.ofNat]. *)
val lean_int32_of_nat : nat -> int#

(** The low 64 bits of a natural number, as an [Int64]: [Int64.ofNat]. *)
val lean_int64_of_nat : nat -> int64_u

(** The low 64 bits of a natural number, as an [ISize]: [ISize.ofNat]. *)
val lean_isize_of_nat : nat -> nativeint_u

(** The low 8 bits of an integer in two's complement, as an [Int8]:
    [Int8.ofInt]. *)
val lean_int8_of_int : lean_int -> int#

(** The low 16 bits of an integer in two's complement, as an [Int16]:
    [Int16.ofInt]. *)
val lean_int16_of_int : lean_int -> int#

(** The low 32 bits of an integer in two's complement, as an [Int32]:
    [Int32.ofInt]. *)
val lean_int32_of_int : lean_int -> int#

(** The low 64 bits of an integer in two's complement, as an [Int64]:
    [Int64.ofInt]. *)
val lean_int64_of_int : lean_int -> int64_u

(** The low 64 bits of an integer in two's complement, as an [ISize]:
    [ISize.ofInt]. *)
val lean_isize_of_int : lean_int -> nativeint_u

(** A [UInt8] as a natural number: [UInt8.toNat] and [UInt8.toBitVec]. *)
val lean_uint8_to_nat : int# -> nat

(** A [UInt16] as a natural number: [UInt16.toNat] and [UInt16.toBitVec]. *)
val lean_uint16_to_nat : int# -> nat

(** A [UInt32] as a natural number: [UInt32.toNat] and [UInt32.toBitVec]. *)
val lean_uint32_to_nat : int# -> nat

(** A [UInt64] as a natural number: [UInt64.toNat] and [UInt64.toBitVec]. *)
val lean_uint64_to_nat : int64_u -> nat

(** A [USize] as a natural number: [USize.toNat] and [USize.toBitVec]. *)
val lean_usize_to_nat : nativeint_u -> nat

(** An [Int8] as an integer: [Int8.toInt]. *)
val lean_int8_to_int : int# -> lean_int

(** An [Int16] as an integer: [Int16.toInt]. *)
val lean_int16_to_int : int# -> lean_int

(** An [Int32] as an integer: [Int32.toInt]. *)
val lean_int32_to_int : int# -> lean_int

(** An [Int64] as an integer: [Int64.toInt] and [Lean.Runtime.ofSmallInt64]. *)
val lean_int64_to_int_sint : int64_u -> lean_int

(** An [ISize] as an integer: [ISize.toInt]. *)
val lean_isize_to_int : nativeint_u -> lean_int

(** An [int], which must not be negative, as a [Nat]. *)
val nat_of_int : int -> nat

(** The value of a [Nat], which must be an immediate. *)
val small_nat_to_int : nat -> int @@ portable

(** An [int] as an [Int]. *)
val int_of_int : int -> lean_int

(** The value of an [Int], which must be an immediate. *)
val small_int_to_int : lean_int -> int

(** The value of a [Nat], if it is an immediate. *)
val nat_to_int_opt : nat -> int option

(** The value of an [Int], if it is an immediate. *)
val int_to_int_opt : lean_int -> int option

(** The decimal digits of a [Nat]. *)
val nat_to_decimal : nat -> string

(** The decimal form of an [Int], with [-] if it is negative. *)
val int_to_decimal : lean_int -> string

(** A [Nat] as an index, where a big [Nat] is out of bounds for every array and
    string. *)
val index : nat -> int

(** A [Nat] as a number of elements to allocate, where no block holds more than
    [limit] elements. As in Lean, any number that cannot be allocated ends the
    program with an out-of-memory error, and is never truncated to a smaller
    number. *)
val count : nat -> limit:int -> int

(** As [count], for elements of one word each. Lean reads their number from a
    [Nat] below [2^below_bits]. *)
val count_words : nat -> limit:int -> below_bits:int -> int
