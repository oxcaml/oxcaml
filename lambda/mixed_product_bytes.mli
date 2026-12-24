(******************************************************************************
 *                             flambda-backend                                *
 *                          Ryan Tjoa, Jane Street                            *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 Jane Street Group LLC                                   *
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

(** Counts the value and flat (non-value) bytes of a layout stored in a mixed
    block, for the purpose of compiling block indices *)

module Byte_count : sig
  type t

  val on_64_bit_arch : t -> int

  val is_zero : t -> bool

  val zero : t

  val add : t -> t -> t
end

type t =
  { value : Byte_count.t;
    flat : Byte_count.t
  }

val block_index_offset_bits : int

val zero : t

val add : t -> t -> t

val count : Lambda.layout -> t

val count_types_shape : Types.mixed_product_shape -> t

val has_value_and_flat : t -> bool

val value_prefix_len : t -> int

val size_in_words : t -> int

val all_value : t -> bool

(* shape_is_all_value shape = all_value (count (Punboxed_product shape)) *)
val shape_is_all_value : Lambda.mixed_block_shape -> bool

(** A path into a layout (identifying some sublayout) can be considered to
    partition the layout into three parts: to the left, at the sublayout, and to
    the right.

    This module counts the number of value and flat bytes in each part, for the
    purpose of computing block indices to the sublayout. Also see
    [jane/doc/extensions/_03-unboxed-types/03-block-indices.md]. *)
module Wrt_path : sig
  type mpb := t

  type t =
    { here : mpb;
      left : mpb;
      right : mpb
    }

  val zero : t

  val add : t -> t -> t

  (** Given an outer layout, and a path into that as a list of positions, count
      value/flat bytes to the left, at, and to the right of that sublayout *)
  val count : Lambda.layout -> int list -> t

  (** Similar to the above, except for the shape of a block (which corresponds
      to a boxed record, while a single layout corresponds to an unboxed record
      (within an array or boxed record). *)
  val count_shape : Lambda.mixed_block_shape -> int -> int list -> t

  val all : t -> mpb

  type offset_and_gap_bytes =
    { offset_bytes : Byte_count.t;
      gap_bytes : Byte_count.t
    }

  (** Compute the offset and gap in bytes for an index to [here]. Returns [None]
      if the index could lead to an "illegal" gap of 2^16 or greater bytes,
      which is the case if either:
      - An index to [here] would have an illegal gap.
      - Conservatively, whether an index to [here] could be deepened to have an
        illegal gap. *)
  val offset_and_gap : t -> offset_and_gap_bytes option
end
