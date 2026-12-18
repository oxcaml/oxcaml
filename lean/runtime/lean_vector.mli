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

(** Persistent vectors, which implement Lean's arrays (see [lean_vector.ml]). An
    array is immutable. An update returns a new array, which shares all of its
    blocks with the original except those on the path from the root to the
    changed elements. *)

(** An array whose elements are stored in leaves of type ['leaf]. *)
type 'leaf t

(** The number of elements. *)
val size : _ t -> int

(** Marks the array as shared. The array must be reachable only from the calling
    domain. Only the mark is written. The mark exists for the sake of the
    elements (see [Lean_share]). For use by [Lean_share] only. *)
val share : _ t -> unit

(** The blocks that contain the elements, and the operations on them. A leaf is
    never written once it is part of an array. *)
module type Leaf = sig
  @@ portable

  (** A leaf. *)
  type t

  (** An element of a leaf. *)
  type element

  (** A leaf contains at most [2^bits] elements. *)
  val bits : int

  (** The mark of an array that only one domain can reach. *)
  val mark : Lean_mark.t

  (** A new leaf with no elements. *)
  val empty : unit -> t

  (** The number of elements. *)
  val length : t -> int

  (** The index must be at least 0 and less than the length. This is not
      checked. *)
  val unsafe_get : t -> int -> element

  (** A new leaf of the given length, whose elements are still to be set. *)
  val create : int -> t

  (** A new leaf of the given length in which every element is the given
      element. *)
  val make : int -> element -> t

  (** Returns a new leaf, even if the result contains all the elements of the
      original. *)
  val sub : t -> int -> int -> t

  (** A new leaf containing the elements of the given leaf followed by the given
      element. *)
  val snoc : t -> element -> t

  (** Only for a leaf that is not yet part of an array. *)
  val unsafe_set : t -> int -> element -> unit

  (** Only for a target leaf that is not yet part of an array. *)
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

  (** An array of the given size in which every element is the given element.
      The size must not be negative. *)
  val make : int -> element -> t

  (** The function is applied to the indices in increasing order. *)
  val init : int -> (int -> element) -> t

  (** The index must be at least 0 and less than the size. This is not
      checked. *)
  val get : t -> int -> element

  (** The index must be at least 0 and less than the size. This is not
      checked. *)
  val set : t -> int -> element -> t

  (** The indices must be at least 0 and less than the size. This is not
      checked. *)
  val swap : t -> int -> int -> t

  (** The array with the element added at the end. *)
  val push : t -> element -> t

  (** The array must not be empty. This is not checked. *)
  val pop : t -> t

  (** [truncate t n] returns the array of the first [n] elements of [t]. [n]
      must be between 0 and the size inclusive. This is not checked. As with
      [pop], the cost is proportional to the depth of the tree, not to the
      size. *)
  val truncate : t -> int -> t

  (** The array of the elements of a buffer. A buffer is a leaf of any length.
      The buffer must not be used afterwards. *)
  val of_buffer : leaf -> t

  (** A new buffer containing the elements of the array. An array can have more
      elements than a buffer can hold, in which case creating the buffer
      fails. *)
  val to_buffer : t -> leaf

  (** A new buffer containing the [len] elements starting at [pos]. Neither
      [pos] nor [len] may be negative, and their sum must not exceed the size.
      This is not checked. *)
  val sub : t -> pos:int -> len:int -> leaf

  (** The array with its elements from [pos] onwards replaced by those of the
      buffer. If the buffer extends past the end of the array, the array is
      extended. [pos] must be between 0 and the size inclusive. This is not
      checked. The buffer is not modified. *)
  val write : t -> pos:int -> leaf -> t

  (** Applies the function to the leaves, in the order of their elements. The
      function must not write to the leaves. *)
  val iter_leaves : t -> (leaf -> unit) -> unit

  (** Compares two arrays element by element over their common indices, one leaf
      at a time. The function is applied, in the order of the elements, to each
      pair of leaves, one from each array, that start at the same index, and to
      [len], the length of the shorter leaf of the pair. The function must not
      write to the leaves. The result is the first non-zero result of the
      function, or 0 if there is none before the end of the shorter array. *)
  val compare_leaves : t -> t -> (leaf -> leaf -> len:int -> int) -> int
end

module Make (L : Leaf) : S with type leaf = L.t and type element = L.element
