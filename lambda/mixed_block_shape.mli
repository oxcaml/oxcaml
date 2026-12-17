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

(** A mixed block shape describes the runtime representation of a block: its
    fields are those of the type definition in the surface language, in the same
    order, with unboxed products flattened and voids erased. *)
type 'a t

type path

module Singleton_mixed_block_element : sig
  type 'a t = private
    | Value of Lambda.value_kind
    | Float_boxed of 'a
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

  val print :
    (Format.formatter -> 'a -> unit) -> Format.formatter -> 'a t -> unit
end

val print : Format.formatter -> _ t -> unit

val of_mixed_block_elements :
  print_locality:(Format.formatter -> 'a -> unit) ->
  'a Lambda.mixed_block_element array ->
  'a t

(** The fields of the block, in order. *)
val flattened_shape : 'a t -> 'a Singleton_mixed_block_element.t array

(** The indexes in the flattened shape of the fields at a path of source field
    indexes. *)
val lookup_path : 'a t -> int list -> int list

(** Translate a top-level source field index to its flattened index. Fails
    loudly if the field does not flatten to exactly one element. *)
val lookup_singleton_field : 'a t -> int -> int

val flattened_length : 'a t -> int

(** The path of source field indexes to a field of the flattened shape. *)
val path_of_flattened_index : 'a t -> int -> int list

(** For each word of the block's fields, in order, whether the GC must not scan
    it. *)
val unscannable_words : 'a t -> bool array

(** Whether a block whose fields' words are [unscannable] has a layout word
    before its first field: that is, whether it is a mixed block whose scan mask
    does not fit in the header. The header mask has [Header_bits.scan_mask_bits]
    bits; a longer block fits if some number of the mask's final bits (at most
    15), repeated, describe every later word. *)
val needs_layout_word : unscannable:bool array -> bool

(** The reserved header bits of a block of [wosize] words with no layout word,
    whose word [i] is unscannable iff [unscannable i]: zero if no word is
    unscannable. *)
val inline_reserved : unscannable:(int -> bool) -> wosize:int -> int

(** The reserved header bits of a mixed block whose layout word is a scan word
    (see [layout_word]), and whose word [i] (not counting its layout word) is
    unscannable iff [unscannable.(i)]. *)
val extended_reserved : unscannable:bool array -> int

(** The reserved header bits of a mixed block with a layout word pointing to a
    layout block. *)
val external_reserved : int

(** The scan words of the layout block for a block whose word [i] (not counting
    its layout word) is unscannable iff [unscannable.(i)], in the canonical form
    which the runtime requires. *)
val layout_words : unscannable:bool array -> Nativeint.t list

(** The layout word of a block. *)
type layout_word =
  | Scan_word of Nativeint.t
      (** The layout word is itself a scan word, which describes the words that
          the header's scan mask does not reach. *)
  | Layout_block of Nativeint.t list
      (** The layout word points to a layout block with these scan words (see
          [layout_words]). *)

(** The layout word of a block whose word [i] (not counting any layout word) is
    unscannable iff [unscannable.(i)]: [None] iff the block does not need one
    (see [needs_layout_word]). It is a scan word if that can describe the block:
    the header mask and the scan word's mask together have
    [Header_bits.scan_mask_bits + Header_bits.scan_word_mask_bits] bits; a
    longer block fits if some number of the scan word's final mask bits,
    repeated, describe every later word. *)
val layout_word : unscannable:bool array -> layout_word option

(** Whether blocks of this shape have a layout word before their first field.
    Only native code has layout words. *)
val has_layout_word : 'a t -> bool

(** The offset in words of a field of the flattened shape from the start of the
    block, allowing for any layout word. *)
val offset_in_words : 'a t -> int -> int

module Field_for_printing : sig
  type 'a shape := 'a t

  type 'a t =
    | Void
    | Unboxed_product
    | Singleton of
        { element : 'a Singleton_mixed_block_element.t;
          offset_in_words : int
              (** From the block's first field, as for [Obj.field]: any layout
                  word is not counted. *)
        }

  val of_shape : 'a shape -> index:int -> 'a t
end
