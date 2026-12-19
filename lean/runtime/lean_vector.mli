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

@@ portable

(** Persistent vectors, of which Lean's arrays are made: see [lean_vector.ml].
    An array is immutable. An update gives a new array, which shares with the
    one updated all but the blocks on the way to what changed. *)

(** An array whose elements are in leaves of the given type. *)
type 'leaf t

(** The number of elements. *)
val size : _ t -> int

(** Marks the array, which only the calling domain can reach, as shared.
    Nothing else changes: this is for what the array holds. Only for
    [Lean_share]. *)
val share : _ t -> unit

(** The blocks that hold the elements, and what is done to them. A leaf is not
    written once an array holds it. *)
module type Leaf = sig
  @@ portable

  (** A leaf. *)
  type t

  (** An element of a leaf. *)
  type element

  (** A leaf holds at most [2^bits] elements. *)
  val bits : int

  (** The mark of an array that one domain can reach. *)
  val mark : Lean_mark.t

  (** A new leaf with no elements. *)
  val empty : unit -> t

  (** The number of elements. *)
  val length : t -> int

  (** The index must be at least 0 and less than the length: it is not
      checked. *)
  val unsafe_get : t -> int -> element

  (** A new leaf of the given length, whose elements are still to be set. *)
  val create : int -> t

  (** A new leaf of the given length, whose elements are all the one given. *)
  val make : int -> element -> t

  (** A new leaf, even if it has all the elements of the one given. *)
  val sub : t -> int -> int -> t

  (** A new leaf with the elements of the one given and then another. *)
  val snoc : t -> element -> t

  (** For a leaf that no array holds yet. *)
  val unsafe_set : t -> int -> element -> unit

  (** For a target that no array holds yet. *)
  val blit : t -> int -> t -> int -> int -> unit
end

module type S = sig
  @@ portable

  (** The type of the leaves. *)
  type leaf

  (** The type of the elements. *)
  type element

  (** An array whose leaves are of type [leaf]. *)
  type nonrec t = leaf t

  (** A new array with no elements. *)
  val empty : unit -> t

  (** An array of the given size, whose elements are all the one given. The size
      must not be negative. *)
  val make : int -> element -> t

  (** The function is applied to the indices in increasing order. *)
  val init : int -> (int -> element) -> t

  (** The index must be at least 0 and less than the size: it is not
      checked. *)
  val get : t -> int -> element

  (** The index must be at least 0 and less than the size: it is not
      checked. *)
  val set : t -> int -> element -> t

  (** The indices must be at least 0 and less than the size: it is not
      checked. *)
  val swap : t -> int -> int -> t

  (** The array with the element added at the end. *)
  val push : t -> element -> t

  (** The array must not be empty: it is not checked. *)
  val pop : t -> t

  (** The array of the first elements of the one given, as many as the
      number, which must be from 0 to the size: it is not checked. As [pop]
      it costs in proportion to the depth of the tree, not to the size. *)
  val truncate : t -> int -> t

  (** The array of the elements of a buffer, which is a leaf of any length.
      The buffer must not be used afterwards. *)
  val of_buffer : leaf -> t

  (** A new buffer with the elements of the array. An array can have more
      elements than a buffer can hold: making the buffer fails then. *)
  val to_buffer : t -> leaf

  (** A new buffer with the [len] elements from [pos]. Neither may be
      negative, nor their sum more than the size: it is not checked. *)
  val sub : t -> pos:int -> len:int -> leaf

  (** The array with the elements of the buffer in place of its own from
      [pos] on, and after them if there are more. [pos] must be from 0 to the
      size: it is not checked. The buffer is only read. *)
  val write : t -> pos:int -> leaf -> t

  (** Applies the function to the leaves, in the order of their elements. It
      must not write them. *)
  val iter_leaves : t -> (leaf -> unit) -> unit

  (** Compares the elements that two arrays have at the same indices, a leaf
      at a time. The function is applied, in the order of the elements, to
      the leaves of the two arrays that hold the same indices and to how many
      elements both have there, which are their first ones; it must not write
      them. The result is the first that the function gives that is not 0, or
      0 once the shorter array has no more elements. *)
  val compare_leaves : t -> t -> (leaf -> leaf -> len:int -> int) -> int
end

module Make (L : Leaf) : S with type leaf = L.t and type element = L.element
