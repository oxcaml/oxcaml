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

(** Lean scalar arrays: [ByteArray] and [FloatArray]. They are persistent
    vectors, as Lean's arrays are here: see [Lean_vector]. *)

(** A scalar array whose leaves are of type ['buffer] and hold elements of type
    ['element]. *)
type ('buffer, 'element) t

(** The number of elements. *)
val size : (_, _) t -> int @@ portable

module type S = sig
  @@ portable

  (** A buffer of elements, which is also the type of the leaves. *)
  type buffer

  (** The type of the elements. *)
  type element

  (** An array of [element]s whose leaves are [buffer]s. *)
  type nonrec t = (buffer, element) t

  (** The empty array: no capacity is reserved. *)
  val create : capacity:int -> t

  (** An array of the given size, whose elements are all the one given. The size
      must not be negative. *)
  val make : int -> element -> t

  (** The function is applied to the indices in increasing order. *)
  val init : int -> (int -> element) -> t

  (** The array of all the elements of the buffer, which must not be used
      afterwards. *)
  val of_buffer : buffer -> t

  (** A new buffer with the elements of the array. An array can have more
      elements than a buffer can hold: making the buffer fails then. *)
  val to_buffer : t -> buffer

  (** A new buffer with the [len] elements from [pos]. Neither may be
      negative, nor their sum more than the size: it is not checked. *)
  val sub : t -> pos:int -> len:int -> buffer

  (** The index must be at least 0 and less than the size: it is not
      checked. *)
  val get : t -> int -> element

  (** The index must be at least 0 and less than the size: it is not
      checked. *)
  val set : t -> int -> element -> t

  (** The array with the element added at the end. *)
  val push : t -> element -> t

  (** The array of the first elements of the one given, as many as the
      number, which must be from 0 to the size: it is not checked. It costs
      in proportion to the logarithm of the size. *)
  val truncate : t -> int -> t

  (** The array with the elements of the buffer in place of its own from
      [pos] on, and after them if there are more. [pos] must be from 0 to the
      size: it is not checked. The buffer is only read. *)
  val write : t -> pos:int -> buffer -> t

  (** Applies the function to buffers that between them hold the elements of
      the array, in order. It must not write them. *)
  val iter_leaves : t -> (buffer -> unit) -> unit

  (** Compares the elements that two arrays have at the same indices. The
      function is applied, in the order of the elements, to two buffers that
      start with the elements of the two arrays from one index on, and to how
      many of them to compare; it must not write the buffers. The result is
      the first that the function gives that is not 0, or 0 once the shorter
      array has no more elements. *)
  val compare_leaves : t -> t -> (buffer -> buffer -> len:int -> int) -> int
end

module Byte_array : S with type buffer = bytes and type element = char

module Float_array : S with type buffer = floatarray and type element = float
