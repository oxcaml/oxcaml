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

(** Lean arrays. They are persistent vectors (see [Lean_vector]): an array is
    never updated in place, and an update costs in proportion to the logarithm
    of the size. The elements are of any type: what types them is the code
    that uses the array. *)

(** A Lean [Array]: a persistent vector whose leaves are blocks with tag 0 of up
    to 32 elements. *)
type t

(** The empty array: no capacity is reserved. *)
val create : capacity:int -> t

(** An array of the given size, whose elements are all the one given. The size
    must not be negative. *)
val make : int -> Obj.t -> t

(** The function is applied to the indices in increasing order. *)
val init : int -> (int -> Obj.t) -> t

(** The array of the elements of the list, in order. *)
val of_list : Obj.t list -> t

(** The list of the elements of the array, in order. *)
val to_list : t -> Obj.t list

(** The number of elements. *)
val size : t -> int

(** The index must be at least 0 and less than the size: it is not checked. *)
val get : t -> int -> Obj.t

(** The index must be at least 0 and less than the size: it is not checked. *)
val set : t -> int -> Obj.t -> t

(** The indices must be at least 0 and less than the size: it is not
    checked. *)
val swap : t -> int -> int -> t

(** The array with the element added at the end. *)
val push : t -> Obj.t -> t

(** The array must not be empty: it is not checked. *)
val pop : t -> t

(** An array with the same elements, each in a field of a new block that no
    other array has, and that this one has once. *)
val copy : t -> t

(** Applies the function to the blocks that hold the elements of the array,
    which are their fields, in the order of the elements. An array of [make]
    holds many of its elements in one block, which the function is given as
    many times as the array has it. [Lean_share] reads the blocks. Nothing
    may write them but [Lean_copy], which replaces the elements of an array
    that [copy] has just given it, and that nothing else can reach, by copies
    of them. *)
val iter_leaves : t -> (Obj.t -> unit) -> unit
