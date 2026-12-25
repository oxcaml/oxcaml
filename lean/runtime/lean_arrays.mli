(******************************************************************************
 *                                   OxCaml                                   *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                             Apache License 2.0                             *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Parts of this file are derived from Lean 4, which is                       *
 * Copyright (c) Microsoft Corporation, Lean FRO, LLC, Amazon.com, Inc. or    *
 * its affiliates, and other contributors, and is released under the Apache   *
 * License, Version 2.0. Those parts have been modified.                      *
 *                                                                            *
 * Licensed under the Apache License, Version 2.0 (the "License"); you may    *
 * not use this file except in compliance with the License. You may obtain a  *
 * copy of the License in the file LICENSE in this directory, or at           *
 *                                                                            *
 *     http://www.apache.org/licenses/LICENSE-2.0                             *
 *                                                                            *
 * Unless required by applicable law or agreed to in writing, software        *
 * distributed under the License is distributed on an "AS IS" BASIS, WITHOUT  *
 * WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the   *
 * License for the specific language governing permissions and limitations    *
 * under the License.                                                         *
 ******************************************************************************)

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Lean's arrays: [Array], [ByteArray], [FloatArray] and [ByteSlice], and the
    network addresses of [Std.Net], which are arrays. This module is included in
    [Lean_runtime], which describes how its functions are called. *)

(** A Lean [Bool]: see [Lean_prim.lean_bool]. *)
type lean_bool := Lean_prim.lean_bool

(** A Lean [Nat]: see [Lean_nat.nat]. *)
type nat := Lean_nat.nat

(** A Lean [Array] of elements of the given type: a [Lean_array.t], whose type
    does not record the type of its elements. Every array in this interface has
    this type, so that an element read from an array has the type of the
    elements stored in it. *)
type 'a lean_array

(** A Lean [ByteArray]: see [Lean_sarray.Byte_array]. *)
type byte_array = Lean_sarray.Byte_array.t

(** A Lean [FloatArray]: see [Lean_sarray.Float_array]. *)
type float_array = Lean_sarray.Float_array.t

(** A Lean [ByteSlice]. *)
type byte_slice

(** The number of elements of an array, as a [Nat]: [Array.size]. *)
val lean_array_get_size : 'a lean_array -> nat

(** The number of elements of an array, as a [USize]: [Array.usize]. *)
val lean_array_size : 'a lean_array -> nativeint_u

(** The element of an array at an index that Lean knows to be in bounds:
    [Array.getInternal]. The index is still checked, and an index out of bounds
    ends the program. *)
val lean_array_fget : 'a lean_array -> nat -> 'a

(** As [lean_array_fget]: [Array.getInternalBorrowed]. *)
val lean_array_fget_borrowed : 'a lean_array -> nat -> 'a

(** As [lean_array_fget], for a [USize] index: [Array.uget]. *)
val lean_array_uget : 'a lean_array -> nativeint_u -> 'a

(** As [lean_array_uget]: [Array.ugetBorrowed]. *)
val lean_array_uget_borrowed : 'a lean_array -> nativeint_u -> 'a

(** The element of an array at an index: [Array.get!Internal]. If the index is
    out of bounds, this panics and returns the default given as the first
    argument. *)
val lean_array_get : 'a -> 'a lean_array -> nat -> 'a

(** As [lean_array_get]: [Array.get!InternalBorrowed]. *)
val lean_array_get_borrowed : 'a -> 'a lean_array -> nat -> 'a

(** An array with the element at an index that Lean knows to be in bounds
    replaced: [Array.set]. The index is still checked, and an index out of
    bounds ends the program. *)
val lean_array_fset : 'a lean_array -> nat -> 'a -> 'a lean_array

(** As [lean_array_fset], for a [USize] index: [Array.uset]. *)
val lean_array_uset : 'a lean_array -> nativeint_u -> 'a -> 'a lean_array

(** An array with the element at an index replaced: [Array.set!]. If the index
    is out of bounds, this panics and returns the array unchanged. *)
val lean_array_set : 'a lean_array -> nat -> 'a -> 'a lean_array

(** An array with an element added at the end: [Array.push]. *)
val lean_array_push : 'a lean_array -> 'a -> 'a lean_array

(** An array without its last element, or the array itself if it is empty:
    [Array.pop]. *)
val lean_array_pop : 'a lean_array -> 'a lean_array

(** An array with the elements at two indices swapped, or the array itself
    unless both are in bounds: [Array.swapIfInBounds]. *)
val lean_array_swap : 'a lean_array -> nat -> nat -> 'a lean_array

(** An array with the elements at two indices that Lean knows to be in bounds
    swapped: [Array.swap]. The indices are still checked, and an index out of
    bounds ends the program. *)
val lean_array_fswap : 'a lean_array -> nat -> nat -> 'a lean_array

(** An empty array with room for the given number of elements:
    [Array.emptyWithCapacity]. Nothing is reserved. A capacity that no array can
    have as its size causes an internal panic. *)
val lean_mk_empty_array_with_capacity : nat -> 'a lean_array

(** An array of the given number of copies of a value: [Array.replicate]. A size
    that no array can have causes an internal panic. *)
val lean_mk_array : nat -> 'a -> 'a lean_array

(** The array of the elements of a list: [Array.mk]. *)
val lean_array_mk : 'a list -> 'a lean_array

(** The list of the elements of an array: [Array.toList]. *)
val lean_array_to_list : 'a lean_array -> 'a list

(** The array itself, as linearity is not checked here: [Array.markLinear]. *)
val lean_array_mark_linear : 'a lean_array -> 'a lean_array

(** The second array, since linearity is not checked here:
    [Array.propagateMark]. *)
val lean_array_propagate_mark : 'a lean_array -> 'b lean_array -> 'b lean_array

(** An empty byte array with room for the given number of bytes:
    [ByteArray.emptyWithCapacity]. Nothing is reserved. A capacity that no byte
    array can have as its size causes an internal panic. *)
val lean_mk_empty_byte_array : nat -> byte_array

(** The byte array of an array of [UInt8]s: [ByteArray.mk]. *)
val lean_byte_array_mk : int lean_array -> byte_array

(** The array of the bytes of a byte array: [ByteArray.data]. *)
val lean_byte_array_data : byte_array -> int lean_array

(** The number of bytes of a byte array, as a [Nat]: [ByteArray.size]. *)
val lean_byte_array_size : byte_array -> nat

(** The byte at a [USize] index that Lean knows to be in bounds:
    [ByteArray.uget]. The index is still checked, and an index out of bounds
    ends the program. *)
val lean_byte_array_uget : byte_array -> nativeint_u -> int#

(** The byte at an index that Lean knows to be in bounds: [ByteArray.get]. The
    index is still checked, and an index out of bounds ends the program. *)
val lean_byte_array_fget : byte_array -> nat -> int#

(** The byte at an index: [ByteArray.get!]. If the index is out of bounds, this
    panics and returns zero. *)
val lean_byte_array_get : byte_array -> nat -> int#

(** As [lean_byte_array_get], returning the byte as a [Nat]:
    [ByteArray.getAsNat!]. *)
val lean_byte_array_get_as_nat : byte_array -> nat -> nat

(** A byte array with the byte at a [USize] index that Lean knows to be in
    bounds replaced: [ByteArray.uset]. The index is still checked, and an index
    out of bounds ends the program. *)
val lean_byte_array_uset : byte_array -> nativeint_u -> int# -> byte_array

(** A byte array with the byte at an index that Lean knows to be in bounds
    replaced: [ByteArray.set]. The index is still checked, and an index out of
    bounds ends the program. *)
val lean_byte_array_fset : byte_array -> nat -> int# -> byte_array

(** A byte array with the byte at an index replaced: [ByteArray.set!]. If the
    index is out of bounds, this panics and returns the byte array unchanged. *)
val lean_byte_array_set : byte_array -> nat -> int# -> byte_array

(** A byte array with a byte added at the end: [ByteArray.push]. *)
val lean_byte_array_push : byte_array -> int# -> byte_array

(** A byte array containing the given number of copies of a byte:
    [ByteArray.replicate]. *)
val lean_byte_array_replicate : nat -> int# -> byte_array

(** A byte array truncated to the given number of bytes, or the byte array
    itself if it is not longer than that: [ByteArray.shrink]. *)
val lean_byte_array_shrink : byte_array -> nat -> byte_array

(** [lean_byte_array_copy_slice src src_off dest dest_off len exact] is [dest]
    with the [len] bytes of [src] starting at [src_off] written at [dest_off]:
    [ByteArray.copySlice]. [len] is reduced so that the bytes lie within [src],
    and [dest_off] is clamped to the size of [dest]. If [src_off] is beyond the
    end of [src], the result is [dest] itself. [exact] is ignored. *)
val lean_byte_array_copy_slice :
  byte_array -> nat -> byte_array -> nat -> nat -> lean_bool -> byte_array

(** The hash of a byte array: [ByteArray.hash]. *)
val lean_byte_array_hash : byte_array -> int64_u

(** The lexicographic [Ordering] of two byte arrays: [ByteArray.compare]. *)
val lean_byte_array_compare : byte_array -> byte_array -> int#

(** Whether one byte array comes before another lexicographically:
    [ByteArray.decidableLT]. *)
val lean_byte_array_dec_lt : byte_array -> byte_array -> lean_bool

(** Whether two byte arrays have the same bytes: [ByteArray.decEq] and
    [ByteArray.beq]. *)
val lean_sarray_dec_eq : byte_array -> byte_array -> lean_bool

(** The [UInt16] stored little-endian at a [USize] byte position of a byte
    array: [ByteArray.ugetUInt16LE]. The position is checked, and a position out
    of bounds ends the program. *)
val lean_byte_array_uget_uint16_le : byte_array -> nativeint_u -> int#

(** The [UInt32] stored little-endian at a [USize] byte position of a byte
    array: [ByteArray.ugetUInt32LE]. The position is checked, and a position out
    of bounds ends the program. *)
val lean_byte_array_uget_uint32_le : byte_array -> nativeint_u -> int#

(** The [UInt64] stored little-endian at a [USize] byte position of a byte
    array: [ByteArray.ugetUInt64LE]. The position is checked, and a position out
    of bounds ends the program. *)
val lean_byte_array_uget_uint64_le : byte_array -> nativeint_u -> int64_u

(** A byte array with a [UInt16] stored little-endian at a [USize] byte
    position: [ByteArray.usetUInt16LE]. The position is checked, and a position
    out of bounds ends the program. *)
val lean_byte_array_uset_uint16_le :
  byte_array -> nativeint_u -> int# -> byte_array

(** A byte array with a [UInt32] stored little-endian at a [USize] byte
    position: [ByteArray.usetUInt32LE]. The position is checked, and a position
    out of bounds ends the program. *)
val lean_byte_array_uset_uint32_le :
  byte_array -> nativeint_u -> int# -> byte_array

(** A byte array with a [UInt64] stored little-endian at a [USize] byte
    position: [ByteArray.usetUInt64LE]. The position is checked, and a position
    out of bounds ends the program. *)
val lean_byte_array_uset_uint64_le :
  byte_array -> nativeint_u -> int64_u -> byte_array

(** The UTF-8 bytes of a string: [String.toByteArray]. *)
val lean_string_to_utf8 : string -> byte_array

(** The string with the bytes of a byte array that is valid UTF-8:
    [String.ofByteArray]. *)
val lean_string_from_utf8_unchecked : byte_array -> string

(** Whether a byte array is valid UTF-8: [ByteArray.validateUTF8]. *)
val lean_string_validate_utf8 : byte_array -> lean_bool

(** An empty float array with room for the given number of elements:
    [FloatArray.emptyWithCapacity]. Nothing is reserved. A capacity that no
    float array can have as its size causes an internal panic. *)
val lean_mk_empty_float_array : nat -> float_array

(** The float array of an array of [Float]s: [FloatArray.mk]. *)
val lean_float_array_mk : float lean_array -> float_array

(** The array of the elements of a float array: [FloatArray.data]. *)
val lean_float_array_data : float_array -> float lean_array

(** The number of elements of a float array, as a [Nat]: [FloatArray.size]. *)
val lean_float_array_size : float_array -> nat

(** The element at a [USize] index that Lean knows to be in bounds:
    [FloatArray.uget]. The index is still checked, and an index out of bounds
    ends the program. *)
val lean_float_array_uget : float_array -> nativeint_u -> float#

(** The element at an index that Lean knows to be in bounds: [FloatArray.get].
    The index is still checked, and an index out of bounds ends the program. *)
val lean_float_array_fget : float_array -> nat -> float#

(** The element at an index: [FloatArray.get!]. If the index is out of bounds,
    this panics and returns zero. *)
val lean_float_array_get : float_array -> nat -> float#

(** A float array with the element at a [USize] index that Lean knows to be in
    bounds replaced: [FloatArray.uset]. The index is still checked, and an index
    out of bounds ends the program. *)
val lean_float_array_uset : float_array -> nativeint_u -> float# -> float_array

(** A float array with the element at an index that Lean knows to be in bounds
    replaced: [FloatArray.set]. The index is still checked, and an index out of
    bounds ends the program. *)
val lean_float_array_fset : float_array -> nat -> float# -> float_array

(** A float array with the element at an index replaced: [FloatArray.set!]. If
    the index is out of bounds, this panics and returns the float array
    unchanged. *)
val lean_float_array_set : float_array -> nat -> float# -> float_array

(** A float array with an element added at the end: [FloatArray.push]. *)
val lean_float_array_push : float_array -> float# -> float_array

(** The number of elements of a byte array or float array, as a [USize]:
    [ByteArray.usize] and [FloatArray.usize]. *)
val lean_sarray_size : ('a, 'b) Lean_sarray.t -> nativeint_u

(** The array itself, as linearity is not checked here: [ByteArray.markLinear]
    and [FloatArray.markLinear]. *)
val lean_sarray_mark_linear : ('a, 'b) Lean_sarray.t -> ('a, 'b) Lean_sarray.t

(** The second array, as linearity is not checked here:
    [ByteArray.propagateMark] and [FloatArray.propagateMark]. *)
val lean_sarray_propagate_mark :
  ('a, 'b) Lean_sarray.t -> ('c, 'd) Lean_sarray.t -> ('c, 'd) Lean_sarray.t

(** Whether two byte slices contain the same bytes: [ByteSlice.beq]. *)
val lean_byteslice_beq : byte_slice -> byte_slice -> lean_bool

(** The IPv4 address that a string denotes in dotted decimal notation, as an
    array of four [UInt8]s, or [None] if it denotes none:
    [Std.Net.IPv4Addr.ofString]. *)
val lean_uv_pton_v4 : string -> int lean_array option

(** An IPv4 address in dotted decimal notation: [Std.Net.IPv4Addr.toString]. *)
val lean_uv_ntop_v4 : int lean_array -> string

(** The IPv6 address that a string denotes, as an array of eight [UInt16]s, or
    [None] if it denotes none: [Std.Net.IPv6Addr.ofString]. A string with a zone
    suffix, such as [%eth0], denotes none. *)
val lean_uv_pton_v6 : string -> int lean_array option

(** An IPv6 address in the notation of RFC 2373: [Std.Net.IPv6Addr.toString]. *)
val lean_uv_ntop_v6 : int lean_array -> string
