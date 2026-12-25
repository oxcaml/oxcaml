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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(* Formats a number for an error message. The number is written in decimal
   unless it is so large that the conversion, which is quadratic, would be slow
   and the message long. *)
let describe_number (n : Lean_nat.lean_int) =
  let bits =
    1
    + Lean_nat.small_nat_to_int
        (Lean_nat.lean_nat_log2 (Lean_nat.lean_nat_abs n))
  in
  if bits <= 1024
  then Lean_nat.int_to_decimal n
  else
    Printf.sprintf "a %snumber of %d bits"
      (if Lean_nat.int_is_neg n then "negative " else "")
      bits

module type Big_int = sig
  type t

  val of_int : int -> t

  val to_int_opt : t -> int option

  val to_int : t -> int

  val to_string : t -> string

  val of_string : string -> t option
end

module Nat = struct
  type t = Lean_nat.nat

  let of_int n =
    if n < 0
    then
      invalid_arg
        (Printf.sprintf
           "Lean_types.Nat.of_int: expected a nonnegative integer, got %d" n)
    else Lean_nat.nat_of_int n

  let to_int_opt = Lean_nat.nat_to_int_opt

  let to_string = Lean_nat.nat_to_decimal

  let to_int n =
    match to_int_opt n with
    | Some n -> n
    | None ->
      failwith
        (Printf.sprintf "Lean_types.Nat.to_int: %s outside 0..%d"
           (describe_number (Lean_nat.lean_nat_to_int n))
           max_int)

  let of_string = Lean_nat.nat_of_decimal
end

module Int = struct
  type t = Lean_nat.lean_int

  let of_int = Lean_nat.int_of_int

  let to_int_opt = Lean_nat.int_to_int_opt

  let to_string = Lean_nat.int_to_decimal

  let to_int n =
    match to_int_opt n with
    | Some n -> n
    | None ->
      failwith
        (Printf.sprintf "Lean_types.Int.to_int: %s outside %d..%d"
           (describe_number n) min_int max_int)

  let of_string = Lean_nat.int_of_decimal
end

module type Small_int = sig
  type t

  val of_int : int -> t

  val to_int : t -> int
end

(* The number [n] if it is in [min..max]. Raises the error of [of_int]
   otherwise. *)
let in_range name ~min ~max n =
  if n < min || n > max
  then
    invalid_arg
      (Printf.sprintf
         "Lean_types.%s.of_int: expected an integer in %d..%d, got %d" name min
         max n)
  else n

module Uint8 = struct
  type t = int

  let of_int n = in_range "Uint8" ~min:0 ~max:0xff n

  let to_int n = n
end

module Uint16 = struct
  type t = int

  let of_int n = in_range "Uint16" ~min:0 ~max:0xffff n

  let to_int n = n
end

module Uint32 = struct
  type t = int

  let of_int n = in_range "Uint32" ~min:0 ~max:0xffff_ffff n

  let to_int n = n
end

(* A signed integer is the unsigned integer with the same bits. [to_int] extends
   the sign bit. *)
module Int8 = struct
  type t = int

  let of_int n = in_range "Int8" ~min:(-0x80) ~max:0x7f n land 0xff

  let to_int n = (n lxor 0x80) - 0x80
end

module Int16 = struct
  type t = int

  let of_int n = in_range "Int16" ~min:(-0x8000) ~max:0x7fff n land 0xffff

  let to_int n = (n lxor 0x8000) - 0x8000
end

module Int32 = struct
  type t = int

  let of_int n =
    in_range "Int32" ~min:(-0x8000_0000) ~max:0x7fff_ffff n land 0xffff_ffff

  let to_int n = (n lxor 0x8000_0000) - 0x8000_0000
end

module Char = struct
  type t = Uchar.t
end

(* Raises the error of [get] for an out-of-bounds index. *)
let index_out_of_bounds what i length =
  invalid_arg
    (Printf.sprintf
       "Lean_types.%s.get: index %d, length %d (expected 0 <= %d < %d)" what i
       length i length)

(* A Lean array is a block with tag zero, regardless of the type of its
   elements. It is never a flat float array. *)
module Array = struct
  type 'a t = Lean_array.t

  let length = Lean_array.size

  let get (a : 'a t) i : 'a =
    if i < 0 || i >= Lean_array.size a
    then index_out_of_bounds "Array" i (Lean_array.size a)
    else Obj.obj (Lean_value.to_obj (Lean_array.get a i))

  let of_list (l : 'a list) : 'a t =
    Lean_array.of_list (Obj.magic l : Lean_value.t list)

  let to_list (a : 'a t) : 'a list =
    (Obj.magic (Lean_array.to_list a : Lean_value.t list) : 'a list)
end

module Byte_array = struct
  module B = Lean_sarray.Byte_array

  type t = B.t

  let length = Lean_sarray.size

  let get t i =
    if i < 0 || i >= length t
    then index_out_of_bounds "Byte_array" i (length t)
    else B.get t i

  let to_bytes = B.to_buffer

  let of_bytes bytes = B.of_buffer (Bytes.copy bytes)
end

module Float_array = struct
  module F = Lean_sarray.Float_array

  type t = F.t

  let length = Lean_sarray.size

  let get t i =
    if i < 0 || i >= length t
    then index_out_of_bounds "Float_array" i (length t)
    else F.get t i

  let to_floatarray = F.to_buffer

  let of_floatarray floats = F.of_buffer (Float.Array.copy floats)
end

module Real_world = struct
  type t = |
end

module Thunk = struct
  type 'a t = Lean_value.t
end

module Task = struct
  type 'a t = Lean_value.t
end
