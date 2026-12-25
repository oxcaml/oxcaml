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

@@ portable

(** Lean arrays. They are persistent vectors (see [Lean_vector]). An array is
    never updated in place, and the cost of an update is proportional to the
    logarithm of the size. The elements may be of any type, which is determined
    by the code that uses the array. *)

(** A Lean [Array], represented as a persistent vector whose leaves are blocks
    with tag 0 and up to 32 elements. *)
type t

(** A new empty array. *)
val empty : unit -> t

(** An array of the given size in which every element is the given element. The
    size must not be negative. *)
val make : int -> Lean_value.t -> t

(** The function is applied to the indices in increasing order. *)
val init : int -> (int -> Lean_value.t) -> t

(** The array of the elements of the list, in order. *)
val of_list : Lean_value.t list -> t

(** The list of the elements of the array, in order. *)
val to_list : t -> Lean_value.t list

(** The number of elements. *)
val size : t -> int

(** The index must be at least 0 and less than the size. This is not checked. *)
val get : t -> int -> Lean_value.t

(** The index must be at least 0 and less than the size. This is not checked. *)
val set : t -> int -> Lean_value.t -> t

(** The indices must be at least 0 and less than the size. This is not checked.
*)
val swap : t -> int -> int -> t

(** The array with the element added at the end. *)
val push : t -> Lean_value.t -> t

(** The array must not be empty. This is not checked. *)
val pop : t -> t

(** An array with the same elements, stored in new leaves. No other array
    contains these leaves, and none of them appears more than once in the
    result. The exception is the leaf of an empty array, which has no fields and
    is shared by all empty arrays. *)
val copy : t -> t

(** Applies the function to the blocks that contain the elements of the array,
    in the order of the elements. The elements are the fields of these blocks.
    In an array created by [make], the same block may appear in several places,
    and the function is then applied to it once for each place. Only [Lean_copy]
    may write the blocks: it replaces the elements of an array that [copy] has
    just returned, and that nothing else can reach, with copies of those
    elements. *)
val iter_leaves : t -> (Obj.t -> unit) -> unit
