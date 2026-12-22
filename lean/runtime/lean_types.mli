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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Types of Lean values, for OxCaml code that uses modules compiled from Lean.
    Its modules have the names of modules of the standard library. It is
    therefore not meant to be opened. *)

(** Natural numbers. *)
module Nat : sig
  (** A Lean [Nat]. A number that fits in an OxCaml [int] is an immediate. Any
      other number is a block whose layout is private to [Lean_nat]. *)
  type t

  (** Raises [Invalid_argument] on a negative number. *)
  val of_int : int -> t

  (** Returns [None] if the number does not fit in an [int]. *)
  val to_int_opt : t -> int option

  (** Raises [Failure] if the number does not fit in an [int]. *)
  val to_int : t -> int

  (** Returns the decimal representation of the number. *)
  val to_string : t -> string

  (** Parses a non-empty sequence of decimal digits. Returns [None] for any
      other string. *)
  val of_string : string -> t option
end

(** Integers. *)
module Int : sig
  (** A Lean [Int]. A number that fits in an OxCaml [int] is an immediate. Any
      other number is a block whose layout is private to [Lean_nat]. *)
  type t

  (** Returns the Lean integer with the same value. *)
  val of_int : int -> t

  (** Returns [None] if the number does not fit in an [int]. *)
  val to_int_opt : t -> int option

  (** Raises [Failure] if the number does not fit in an [int]. *)
  val to_int : t -> int

  (** Returns the decimal representation of the number. *)
  val to_string : t -> string

  (** Parses a non-empty sequence of decimal digits, optionally preceded by a
      minus sign. Returns [None] for any other string. *)
  val of_string : string -> t option
end

(** The signature of the integers of at most 32 bits. Such an integer is an
    immediate. An unsigned integer is represented as the OxCaml integer with the
    same value, and a signed integer as the unsigned integer with the same bits
    (see [Lean_fixed_int]). *)
module type Small_int = sig
  (** A Lean integer of the type. *)
  type t

  (** Raises [Invalid_argument] on a number outside the range of the type. *)
  val of_int : int -> t

  (** Returns the OxCaml integer with the same value. *)
  val to_int : t -> int
end

(** The integers from 0 to 255: [UInt8]. *)
module Uint8 : Small_int

(** The integers from 0 to 65535: [UInt16]. *)
module Uint16 : Small_int

(** The integers from 0 to 4294967295: [UInt32]. *)
module Uint32 : Small_int

(** The integers from -128 to 127: [Int8]. *)
module Int8 : Small_int

(** The integers from -32768 to 32767: [Int16]. *)
module Int16 : Small_int

(** The integers from -2147483648 to 2147483647: [Int32]. *)
module Int32 : Small_int

(** Unicode scalar values. *)
module Char : sig
  (** A Lean [Char], represented as the [Uchar.t] with the same value. *)
  type t = Uchar.t
end

(** Immutable arrays. *)
module Array : sig
  (** A Lean [Array] with elements of type ['a] (see [Lean_array]). The array is
      never a flat float array. Float elements are boxed. *)
  type 'a t

  (** The number of elements. *)
  val length : 'a t -> int

  (** Raises [Invalid_argument] if the index is out of bounds. *)
  val get : 'a t -> int -> 'a

  (** Returns an array of the elements of the list, in the same order. *)
  val of_list : 'a list -> 'a t

  (** Returns a list of the elements of the array, in the same order. *)
  val to_list : 'a t -> 'a list
end

(** Immutable arrays of bytes. *)
module Byte_array : sig
  (** A Lean [ByteArray] (see [Lean_sarray]). *)
  type t

  (** The number of bytes. *)
  val length : t -> int

  (** Raises [Invalid_argument] if the index is out of bounds. *)
  val get : t -> int -> char

  (** Returns a copy of the bytes in the array. *)
  val to_bytes : t -> bytes

  (** Returns an array containing a copy of the bytes. *)
  val of_bytes : bytes -> t
end

(** Immutable arrays of floats. *)
module Float_array : sig
  (** A Lean [FloatArray] (see [Lean_sarray]). *)
  type t

  (** The number of elements. *)
  val length : t -> int

  (** Raises [Invalid_argument] if the index is out of bounds. *)
  val get : t -> int -> float

  (** Returns a copy of the elements of the array. *)
  val to_floatarray : t -> floatarray

  (** Returns an array containing a copy of the elements. *)
  val of_floatarray : floatarray -> t
end

(** The state of [IO]. *)
module Real_world : sig
  (** The state of [IO], which is a type argument of the types that have the
      state of [ST] as a parameter: [IO.RealWorld]. No value has this type. *)
  type t
end

(** Thunks. This module has no function on them: OxCaml code passes them to Lean
    code. *)
module Thunk : sig
  (** A Lean [Thunk] whose value is of type ['a]. *)
  type 'a t
end

(** Tasks. This module has no function on them: OxCaml code passes them to Lean
    code. *)
module Task : sig
  (** A Lean [Task] whose result is of type ['a]. *)
  type 'a t
end
