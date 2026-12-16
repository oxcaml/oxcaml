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

(** Lean scalar arrays: [ByteArray] and [FloatArray]. They work as Lean's
    arrays do here: see [Lean_array]. *)

type ('buffer, 'element) t

val size : (_, _) t -> int @@ portable

module type S = sig
  type buffer

  type element

  type nonrec t = (buffer, element) t

  (** The array of all the elements of the buffer, which must not be used
      afterwards. *)
  val of_buffer : buffer -> t @@ portable

  val create : capacity:int -> t @@ portable

  (** The buffer of the array, which may be longer than the array and must not
      be updated. *)
  val buffer : t -> buffer @@ portable

  (** A buffer holding exactly the elements of the array, which must not be
      updated. *)
  val exact_buffer : t -> buffer

  (** The index must be less than the size: it is not checked. *)
  val get : t -> int -> element @@ portable

  (** The index must be less than the size: it is not checked. *)
  val set : t -> int -> element -> t

  val push : t -> element -> t

  (** The array of the given size, which must not be less than that of the
      array given, whose buffer is that of the latter after the function has
      set the [len] elements from [pos] in it. If those elements would not all
      be within that size, the array is returned as it is and the function is
      not called. *)
  val overwrite : t -> pos:int -> len:int -> size:int -> (buffer -> unit) -> t

  (** Marks the array, which only the calling domain can reach, as shared. Only
      for [Lean_share]. *)
  val share : t -> unit @@ portable
end

module Byte_array : S with type buffer = bytes and type element = char

module Float_array : S with type buffer = floatarray and type element = float
