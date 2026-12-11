(******************************************************************************
 *                                  OxCaml                                    *
 *                        Xavier Clerc, Jane Street                           *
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

(** A mixed block shape is essentially the runtime representation of a block
    ({i i.e.}) value prefix and flat suffix), and the permutation from the type
    definition in the surface language to that representation. *)
type t

type path

module Singleton_mixed_block_element : sig
  type t = private
    | Value of Lambda.value_kind
    | Float64
    | Float32
    | Bits8
    | Bits16
    | Bits32
    | Bits64
    | Vec128
    | Vec256
    | Vec512
    | Mask
    | Word
    | Untagged_immediate

  val print : Format.formatter -> t -> unit
end

val print : Format.formatter -> t -> unit

val of_mixed_block_elements : Lambda.mixed_block_element array -> t

val value_prefix : t -> Singleton_mixed_block_element.t array

val flat_suffix : t -> Singleton_mixed_block_element.t array

val value_prefix_len : t -> int

(** Access to the shape, as flattened and following the runtime restriction. *)
val flattened_reordered_shape : t -> Singleton_mixed_block_element.t array

val lookup_path_producing_new_indexes : t -> int list -> int list

(** Translate a top-level source field index to its flattened, reordered index.
    Fails loudly if the field does not flatten to exactly one element. *)
val lookup_singleton_field : t -> int -> int

val new_indexes_to_old_indexes : t -> int array

val new_block_length : t -> int

val new_index_to_old_path : t -> int -> int list

module Field_for_printing : sig
  type shape := t

  type t =
    | Void
    | Unboxed_product
    | Singleton of
        { element : Singleton_mixed_block_element.t;
          offset_in_words : int
        }

  val of_shape : shape -> index:int -> t
end
