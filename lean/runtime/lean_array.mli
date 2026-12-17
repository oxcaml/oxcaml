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

(** Lean arrays. An update happens in place, and the array that was updated
    is copied if it is used again. The elements are of any type: what types
    them is the code that uses the array. *)

type t

val create : capacity:int -> t

val make : int -> Obj.t -> t

val init : int -> (int -> Obj.t) -> t

val of_list : Obj.t list -> t

val to_list : t -> Obj.t list

val size : t -> int

(** The index must be less than the size: it is not checked. *)
val get : t -> int -> Obj.t

(** The index must be less than the size: it is not checked. *)
val set : t -> int -> Obj.t -> t

(** The indices must be less than the size: it is not checked. *)
val swap : t -> int -> int -> t

val push : t -> Obj.t -> t

(** The array must not be empty: it is not checked. *)
val pop : t -> t

(** The block of the elements, which may be longer than the array. Only for
    [Lean_copy], which fills the buffer of an array that it has just made, and
    which may put a block there only where there is one: where all are
    immediate values, the collector may not be looking into the buffer. *)
val buffer : t -> Obj.t

(** Marks the array, which only the calling domain can reach, as shared. Only
    for [Lean_share]. *)
val share : t -> unit
