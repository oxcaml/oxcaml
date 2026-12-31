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

(* Lean scalar arrays: [ByteArray] and [FloatArray]. They are persistent vectors
   (see [lean_vector.ml]) whose leaves are, respectively, byte sequences of up
   to 256 bytes and arrays of up to 32 unboxed floats. *)

type ('buffer, 'element) t = 'buffer Lean_vector.t

let size = Lean_vector.size

module type S = sig
  @@ portable

  type buffer

  type element

  type nonrec t = (buffer, element) t

  val empty : unit -> t

  val make : int -> element -> t

  val init : int -> (int -> element) -> t

  val of_buffer : buffer -> t

  val to_buffer : t -> buffer

  val sub : t -> pos:int -> len:int -> buffer

  val get : t -> int -> element

  val set : t -> int -> element -> t

  val push : t -> element -> t

  val truncate : t -> int -> t

  val write : t -> pos:int -> buffer -> t

  val iter_leaves : t -> (buffer -> unit) -> unit

  val compare_leaves : t -> t -> (buffer -> buffer -> len:int -> int) -> int
end

module Make (L : Lean_vector.Leaf) = struct
  include Lean_vector.Make (L)

  type buffer = L.t
end

module Byte_array = Make (struct
  type t = bytes

  type element = char

  let bits = 8

  let mark = Lean_mark.byte_array

  let empty () = Bytes.create 0

  let length = Bytes.length

  let unsafe_get = Bytes.unsafe_get

  let create = Bytes.create

  let make = Bytes.make

  let sub leaf pos len = Bytes.sub leaf pos len

  let snoc leaf element =
    let length = Bytes.length leaf in
    let copy = Bytes.create (length + 1) in
    Bytes.unsafe_blit leaf 0 copy 0 length;
    Bytes.unsafe_set copy length element;
    copy

  let unsafe_set = Bytes.unsafe_set

  let blit source pos target at len = Bytes.blit source pos target at len
end)

module Float_array = Make (struct
  type t = floatarray

  type element = float

  let bits = 5

  let mark = Lean_mark.float_array

  let empty () = Float.Array.create 0

  let length = Float.Array.length

  let unsafe_get = Float.Array.unsafe_get

  let create = Float.Array.create

  let make = Float.Array.make

  let sub = Float.Array.sub

  let snoc leaf element =
    let length = Float.Array.length leaf in
    let copy = Float.Array.create (length + 1) in
    Float.Array.blit leaf 0 copy 0 length;
    Float.Array.unsafe_set copy length element;
    copy

  let unsafe_set = Float.Array.unsafe_set

  let blit = Float.Array.blit
end)
