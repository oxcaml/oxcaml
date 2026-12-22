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

(** Lean scalar arrays: [ByteArray] and [FloatArray]. Like Lean arrays in this
    runtime, they are persistent vectors (see [Lean_vector]). *)

(** A scalar array whose leaves are of type ['buffer] and contain elements of
    type ['element]. *)
type ('buffer, 'element) t

(** The number of elements. *)
val size : (_, _) t -> int @@ portable

(** The operations on the scalar arrays of one type of element. *)
module type S = sig
  @@ portable

  (** The type of buffers of elements, which is also the type of the leaves. *)
  type buffer

  (** The type of the elements. *)
  type element

  (** An array of [element]s whose leaves are [buffer]s. *)
  type nonrec t = (buffer, element) t

  (** A new empty array. *)
  val empty : unit -> t

  (** An array of the given size in which every element is the given element.
      The size must not be negative. *)
  val make : int -> element -> t

  (** The function is applied to the indices in increasing order. *)
  val init : int -> (int -> element) -> t

  (** The array of all the elements of the buffer. The buffer must not be used
      afterwards. *)
  val of_buffer : buffer -> t

  (** A new buffer containing the elements of the array. An array can have more
      elements than a buffer can hold, in which case creating the buffer fails.
  *)
  val to_buffer : t -> buffer

  (** A new buffer containing the [len] elements starting at [pos]. Neither
      [pos] nor [len] may be negative, and their sum must not exceed the size.
      This is not checked. *)
  val sub : t -> pos:int -> len:int -> buffer

  (** The index must be at least 0 and less than the size. This is not checked.
  *)
  val get : t -> int -> element

  (** The index must be at least 0 and less than the size. This is not checked.
  *)
  val set : t -> int -> element -> t

  (** The array with the element added at the end. *)
  val push : t -> element -> t

  (** [truncate t n] returns the array of the first [n] elements of [t]. [n]
      must be between 0 and the size inclusive. This is not checked. The cost is
      proportional to the logarithm of the size. *)
  val truncate : t -> int -> t

  (** The array with its elements from [pos] onwards replaced by those of the
      buffer. If the buffer extends past the end of the array, the array is
      extended. [pos] must be between 0 and the size inclusive. This is not
      checked. The buffer is not modified. *)
  val write : t -> pos:int -> buffer -> t

  (** Applies the function, in order, to buffers that together contain the
      elements of the array. The function must not write to the buffers. *)
  val iter_leaves : t -> (buffer -> unit) -> unit

  (** Compares two arrays element by element over their common indices. The
      function is applied repeatedly, in the order of the elements, to two
      buffers and a length [len]. The buffers start with the elements of the two
      arrays from the same index, and [len] is the number of elements to
      compare. The function must not write to the buffers. The result is the
      first non-zero result of the function, or 0 if there is none before the
      end of the shorter array. *)
  val compare_leaves : t -> t -> (buffer -> buffer -> len:int -> int) -> int
end

(** Lean's [ByteArray]. A leaf holds at most 256 bytes. *)
module Byte_array : S with type buffer = bytes and type element = char

(** Lean's [FloatArray]. A leaf holds at most 32 floats, which are unboxed. *)
module Float_array : S with type buffer = floatarray and type element = float
