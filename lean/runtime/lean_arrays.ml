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

(* The functions on Lean's arrays: [Array], [ByteArray], [FloatArray] and
   [ByteSlice], and the network addresses of [Std.Net], which Lean represents
   as arrays. The data structures are in [lean_array.ml] and
   [lean_sarray.ml]. *)

open Lean_prim
open Lean_nat
open Lean_hash
open Lean_panic

type 'a lean_array = Lean_array.t

let index_panic default = lean_panic_fn default "Error: index out of bounds"

(* Lean uses the unchecked operations on arrays only where it has a proof that
   the index is in bounds, and its own runtime does not check the index. Here
   the index is checked, and an index out of bounds ends the program. The valid
   indices are those below [size]. An index of [max_int] stands for any greater
   index too (see [index] and [usize_to_int]). *)
let[@inline never] out_of_bounds i ~size =
  Lean_exit.prerr_line
    (Printf.sprintf
       "INTERNAL PANIC: out of bounds in an unchecked array access: index \
        %d%s outside [0,%d)"
       i
       (if i = max_int then " or greater" else "")
       size);
  Lean_exit.abort ()

(* Arrays *)

let[@inline] lean_array_get_size (a : 'a lean_array) =
  nat_of_int (Lean_array.size a)

let[@inline] lean_array_size (a : 'a lean_array) =
  nativeint_u_of_int (Lean_array.size a)

(* The unchecked accesses also compare the index with the size: see
   [out_of_bounds]. *)

let[@inline] array_get (a : 'a lean_array) i : 'a =
  if i < Lean_array.size a
  then of_value (Lean_array.get a i)
  else out_of_bounds i ~size:(Lean_array.size a)

let[@inline] lean_array_fget (a : 'a lean_array) i : 'a = array_get a (index i)

let[@inline] lean_array_fget_borrowed (a : 'a lean_array) i : 'a =
  lean_array_fget a i

let[@inline] lean_array_uget (a : 'a lean_array) i : 'a =
  array_get a (usize_to_int i)

let[@inline] lean_array_uget_borrowed (a : 'a lean_array) i : 'a =
  lean_array_uget a i

let[@inline] lean_array_get (default : 'a) (a : 'a lean_array) i : 'a =
  let i = index i in
  if i < Lean_array.size a
  then of_value (Lean_array.get a i)
  else index_panic default

let[@inline] lean_array_get_borrowed default a i = lean_array_get default a i

let[@inline] array_update (a : 'a lean_array) i (v : 'a) : 'a lean_array =
  if i < Lean_array.size a
  then Lean_array.set a i (to_value v)
  else out_of_bounds i ~size:(Lean_array.size a)

let[@inline] lean_array_fset (a : 'a lean_array) i (v : 'a) : 'a lean_array =
  array_update a (index i) v

let[@inline] lean_array_uset (a : 'a lean_array) i (v : 'a) : 'a lean_array =
  array_update a (usize_to_int i) v

let[@inline] lean_array_set (a : 'a lean_array) i (v : 'a) : 'a lean_array =
  let i = index i in
  if i < Lean_array.size a
  then Lean_array.set a i (to_value v)
  else index_panic a

let lean_array_push (a : 'a lean_array) (v : 'a) : 'a lean_array =
  Lean_array.push a (to_value v)

let lean_array_pop (a : 'a lean_array) : 'a lean_array =
  if Lean_array.size a = 0 then a else Lean_array.pop a

let lean_array_swap (a : 'a lean_array) i j : 'a lean_array =
  let i = index i and j = index j and n = Lean_array.size a in
  if i < n && j < n
  then Lean_array.swap a i j
  else a

(* [Array.swap], which takes proofs that the indices are in bounds, so Lean does
   not check them. *)
let lean_array_fswap (a : 'a lean_array) i j : 'a lean_array =
  let i = index i and j = index j and n = Lean_array.size a in
  if i >= n
  then out_of_bounds i ~size:n
  else if j >= n
  then out_of_bounds j ~size:n
  else Lean_array.swap a i j

(* No room is reserved for the elements. A capacity that Lean could not
   allocate ends the program, as in Lean. *)
let lean_mk_empty_array_with_capacity (n : nat) : 'a lean_array =
  let (_ : int) = count_words n ~limit:Sys.max_array_length ~below_bits:63 in
  Lean_array.empty ()

(* Lean reads the size from any [Nat] below [2^64]. *)
let lean_mk_array n (v : 'a) : 'a lean_array =
  Lean_array.make
    (count_words n ~limit:Sys.max_array_length ~below_bits:64)
    (to_value v)

let lean_array_mk (l : 'a list) : 'a lean_array =
  Lean_array.of_list (Obj.magic l : Lean_value.t list)

let lean_array_to_list (a : 'a lean_array) : 'a list =
  (Obj.magic (Lean_array.to_list a : Lean_value.t list) : 'a list)

let[@inline] lean_array_mark_linear (a : 'a lean_array) = a

let[@inline] lean_array_propagate_mark (_ : 'a lean_array) (a : 'b lean_array)
    =
  a

(* Byte arrays *)

module Byte_array = Lean_sarray.Byte_array

type byte_array = Byte_array.t

(* A [UInt8] as a [char]. A [UInt8] is always below 256. *)
let[@inline] byte v = Char.unsafe_chr (tag v)

let[@inline] byte_size (b : byte_array) = Lean_sarray.size b

let lean_mk_empty_byte_array (n : nat) : byte_array =
  let (_ : int) = count n ~limit:Sys.max_string_length in
  Byte_array.empty ()

(* The elements are [UInt8]s, which are below 256. *)
let lean_byte_array_mk (a : int lean_array) =
  Byte_array.init (Lean_array.size a) (fun i ->
      Char.unsafe_chr (of_value (Lean_array.get a i)))

let lean_byte_array_data b : int lean_array =
  let buffer = Byte_array.to_buffer b in
  Lean_array.init (byte_size b) (fun i ->
      to_value (Char.code (Bytes.unsafe_get buffer i)))

let[@inline] lean_byte_array_size b = nat_of_int (byte_size b)

let[@inline] bytes_get b i =
  if i < byte_size b
  then Char.code (Byte_array.get b i)
  else out_of_bounds i ~size:(byte_size b)

let[@inline] lean_byte_array_uget b i = untag (bytes_get b (usize_to_int i))

let[@inline] lean_byte_array_fget b i = untag (bytes_get b (index i))

let byte_array_get b i =
  let i = index i in
  if i < byte_size b then Char.code (Byte_array.get b i) else index_panic 0

let[@inline] lean_byte_array_get b i = untag (byte_array_get b i)

let[@inline] lean_byte_array_get_as_nat b i = nat_of_int (byte_array_get b i)

let[@inline] bytes_update b i v =
  if i < byte_size b
  then Byte_array.set b i (byte v)
  else out_of_bounds i ~size:(byte_size b)

let lean_byte_array_uset b i v = bytes_update b (usize_to_int i) v

let lean_byte_array_fset b i v = bytes_update b (index i) v

let lean_byte_array_set b i v =
  let i = index i in
  if i < byte_size b then Byte_array.set b i (byte v) else index_panic b

let lean_byte_array_push b v = Byte_array.push b (byte v)

let lean_byte_array_replicate n v =
  Byte_array.make (count n ~limit:Sys.max_string_length) (byte v)

let lean_byte_array_shrink b n =
  let n = index n in
  if n >= byte_size b then b else Byte_array.truncate b n

let lean_byte_array_copy_slice src src_off dest dest_off len (_ : int#) =
  let ssz = byte_size src and dsz = byte_size dest in
  let src_off = index src_off in
  if src_off > ssz
  then dest
  else
    let len = min (index len) (ssz - src_off) in
    let pos = min (index dest_off) dsz in
    Byte_array.write dest ~pos (Byte_array.sub src ~pos:src_off ~len)

(* The string is made from a new buffer, which nothing else writes. *)
let[@inline] bytes_as_string b =
  Bytes.unsafe_to_string (Byte_array.to_buffer b)

let lean_byte_array_hash b =
  hash_string (bytes_as_string b) ~pos:0 ~len:(byte_size b)

let byte_array_compare a b =
  let c =
    Byte_array.compare_leaves a b (fun a b ~len ->
        memcmp (Bytes.unsafe_to_string a) (Bytes.unsafe_to_string b) 0 0 len)
  in
  if c <> 0 then c else Int.compare (byte_size a) (byte_size b)

let lean_byte_array_compare a b = ordering (byte_array_compare a b)

let lean_byte_array_dec_lt a b = of_bool (byte_array_compare a b < 0)

let lean_sarray_dec_eq a b =
  of_bool (byte_size a = byte_size b && byte_array_compare a b = 0)

let[@inline] bytes_in_bounds b pos ~len = pos <= byte_size b - len

(** The valid positions for [len] bytes in [b] are those below
    [byte_size b - len + 1]. *)
let[@inline never] bytes_out_of_bounds b pos ~len =
  out_of_bounds pos ~size:(max 0 (byte_size b - len + 1))

let lean_byte_array_uget_uint16_le b i =
  let pos = usize_to_int i in
  if not (bytes_in_bounds b pos ~len:2) then bytes_out_of_bounds b pos ~len:2;
  untag (Bytes.get_uint16_le (Byte_array.sub b ~pos ~len:2) 0)

let lean_byte_array_uget_uint32_le b i =
  let pos = usize_to_int i in
  if not (bytes_in_bounds b pos ~len:4) then bytes_out_of_bounds b pos ~len:4;
  low32 (Int32.to_int (Bytes.get_int32_le (Byte_array.sub b ~pos ~len:4) 0))

let lean_byte_array_uget_uint64_le b i =
  let pos = usize_to_int i in
  if not (bytes_in_bounds b pos ~len:8) then bytes_out_of_bounds b pos ~len:8;
  unbox_int64 (Bytes.get_int64_le (Byte_array.sub b ~pos ~len:8) 0)

(** [b] with the [len] bytes from [i] replaced by those that [write] stores in a
    buffer. *)
let[@inline] bytes_overwrite b i ~len write =
  let pos = usize_to_int i in
  if not (bytes_in_bounds b pos ~len)
  then bytes_out_of_bounds b pos ~len
  else
    let buffer = Bytes.create len in
    write buffer;
    Byte_array.write b ~pos buffer

let lean_byte_array_uset_uint16_le b i v =
  let v = tag v in
  bytes_overwrite b i ~len:2 (fun buffer -> Bytes.set_uint16_le buffer 0 v)

let lean_byte_array_uset_uint32_le b i v =
  let v = Int32.of_int (tag v) in
  bytes_overwrite b i ~len:4 (fun buffer -> Bytes.set_int32_le buffer 0 v)

let lean_byte_array_uset_uint64_le b i v =
  let v = box_int64 v in
  bytes_overwrite b i ~len:8 (fun buffer -> Bytes.set_int64_le buffer 0 v)

let lean_string_to_utf8 s = Byte_array.of_buffer (Bytes.of_string s)

let lean_string_from_utf8_unchecked b = bytes_as_string b

let lean_string_validate_utf8 b =
  of_bool (Bytes.is_valid_utf_8 (Byte_array.to_buffer b))

(* Float arrays *)

module Float_array = Lean_sarray.Float_array

type float_array = Float_array.t

let[@inline] floats_size (a : float_array) = Lean_sarray.size a

let lean_mk_empty_float_array (n : nat) : float_array =
  let (_ : int) =
    count_words n ~limit:Sys.max_floatarray_length ~below_bits:63
  in
  Float_array.empty ()

let lean_float_array_mk (a : float lean_array) =
  Float_array.init (Lean_array.size a) (fun i -> of_value (Lean_array.get a i))

let lean_float_array_data a : float lean_array =
  let buffer = Float_array.to_buffer a in
  Lean_array.init (floats_size a) (fun i ->
      to_value (Float.Array.unsafe_get buffer i))

let[@inline] lean_float_array_size a = nat_of_int (floats_size a)

let[@inline] floats_get a i =
  if i < floats_size a
  then Float_array.get a i
  else out_of_bounds i ~size:(floats_size a)

let[@inline] lean_float_array_uget a i =
  unbox_float (floats_get a (usize_to_int i))

let[@inline] lean_float_array_fget a i = unbox_float (floats_get a (index i))

let float_array_get a i =
  let i = index i in
  if i < floats_size a then Float_array.get a i else index_panic 0.

let[@inline] lean_float_array_get a i = unbox_float (float_array_get a i)

let[@inline] floats_update a i x =
  if i < floats_size a
  then Float_array.set a i x
  else out_of_bounds i ~size:(floats_size a)

let lean_float_array_uset a i x = floats_update a (usize_to_int i) (box_float x)

let lean_float_array_fset a i x = floats_update a (index i) (box_float x)

let lean_float_array_set a i x =
  let i = index i in
  if i < floats_size a then Float_array.set a i (box_float x) else index_panic a

let lean_float_array_push a x = Float_array.push a (box_float x)

(** The size of a [ByteArray] or of a [FloatArray]. *)
let lean_sarray_size (a : (_, _) Lean_sarray.t) =
  nativeint_u_of_int (Lean_sarray.size a)

let[@inline] lean_sarray_mark_linear (a : (_, _) Lean_sarray.t) = a

let[@inline] lean_sarray_propagate_mark (_ : (_, _) Lean_sarray.t)
    (a : (_, _) Lean_sarray.t) =
  a

(* A [ByteSlice]: a byte array and two positions. *)
type byte_slice =
  { bytes : byte_array;
    start : nat;
    stop : nat
  }

(** The positions in [bytes] of the first byte of a slice and of the byte after
    its last byte. As in [ByteSlice.toByteArray], a position past the end of
    [bytes] is taken to be the end, and a slice that stops before it starts is
    empty. *)
let byte_slice_bounds { bytes; start; stop } =
  let size = byte_size bytes in
  let start = min (index start) size in
  start, max start (min (index stop) size)

let lean_byteslice_beq (a : byte_slice) (b : byte_slice) =
  let a_start, a_stop = byte_slice_bounds a in
  let b_start, b_stop = byte_slice_bounds b in
  let len = a_stop - a_start in
  of_bool
    (a == b
    || len = b_stop - b_start
       && Bytes.equal
            (Byte_array.sub a.bytes ~pos:a_start ~len)
            (Byte_array.sub b.bytes ~pos:b_start ~len))

(* Network addresses. A [Std.Net.IPv4Addr] is an array of four [UInt8]s, and a
   [Std.Net.IPv6Addr] is an array of eight [UInt16]s. [Unix] represents either
   address as the string of its bytes in network order, which is the order of
   the octets, and has the most significant byte of each segment first. *)

external bytes_of_inet_addr : Unix.inet_addr -> string = "%identity"

external inet_addr_of_bytes : string -> Unix.inet_addr = "%identity"

(** The bytes of the address that [s] denotes, if there are [length] of them.
    [Unix] accepts an address of either version and rejects a string that
    contains a NUL, as Lean does. *)
let parse_address s ~length =
  match bytes_of_inet_addr (Unix.inet_addr_of_string s) with
  | bytes when String.length bytes = length -> Some bytes
  | _ | (exception Failure _) -> None

let print_address ~length byte =
  Unix.string_of_inet_addr
    (inet_addr_of_bytes (String.init length (fun i -> Char.chr (byte i))))

let lean_uv_pton_v4 s : int lean_array option =
  Option.map
    (fun bytes -> Lean_array.init 4 (fun i -> to_value (byte_at bytes i)))
    (parse_address s ~length:4)

let lean_uv_ntop_v4 (octets : int lean_array) =
  print_address ~length:4 (fun i -> array_get octets i land 0xff)

(* Lean rejects a zone suffix such as [%eth0], which the C library might
   accept. *)
let lean_uv_pton_v6 s : int lean_array option =
  if String.contains s '%'
  then None
  else
    Option.map
      (fun bytes ->
        Lean_array.init 8 (fun i ->
            to_value
              ((byte_at bytes (2 * i) lsl 8) lor byte_at bytes ((2 * i) + 1))))
      (parse_address s ~length:16)

let lean_uv_ntop_v6 (segments : int lean_array) =
  print_address ~length:16 (fun i ->
      (array_get segments (i / 2) lsr (8 * (1 - (i mod 2)))) land 0xff)
