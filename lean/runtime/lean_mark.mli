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

(** Marks for the objects of the runtime and for arrays. Each such object has a
    mark as its first field. The mark records the kind of the object. An object
    that represents an external object of Lean has no mark, and is identified by
    its tag (see [external_object]). *)

(** The kind of a marked object. [Nothing] is used for anything that is not a
    mark. *)
type kind = private
  | Array
  | Byte_array
  | Float_array
  | Ref
  | Thunk
  | Task
  | Nothing

(** Marks are compared with [==]. *)
type t : immutable_data

(** The kind of the object that carries the mark. *)
val kind : t -> kind

(** The mark of an array. *)
val array : t

(** The mark of a [ByteArray]. *)
val byte_array : t

(** The mark of a [FloatArray]. *)
val float_array : t

(** The mark of a reference. *)
val reference : t

(** The mark of a thunk. *)
val thunk : t

(** The mark of a task. *)
val task : t

(** The result of [find] for anything that is not a mark. *)
val nothing : t

(** The value itself if it is a mark, and [nothing] otherwise. A traversal
    applies [find] to the first field of each block that could be an object with
    a mark (see [Lean_block.classify]). The result is a mark and not an option,
    so that [find] allocates nothing and [kind] can be applied to the result
    directly. *)
val find : Obj.t -> t

(** An upper bound on the number of fields of an object that has a mark. All
    those fields are values. A block with more fields, or one whose first field
    is not a value, therefore has no mark, and its first field need not be
    examined. *)
val max_fields : int

(** A copy of [block] that has the tag of an OxCaml object, for a new object of
    the runtime that represents an external object of Lean, such as a handle.
    Like Lean's external objects, a block with that tag is rejected by
    [Lean_copy] and kept unchanged by [Lean_share_common], which would otherwise
    treat it as a constructor and could replace it, or a block that it refers
    to, by a copy or by an equal block. The result replaces [block], to which
    nothing else may refer. *)
val external_object : 'a -> 'a
