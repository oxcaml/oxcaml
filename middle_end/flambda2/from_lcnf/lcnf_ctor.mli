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

(** The layout of Lean's constructors as OxCaml values.

    Constructors are numbered in the same way as OxCaml constructors. Those
    without fields are represented as tagged immediates and the others as
    blocks. The two groups are numbered separately, each from 0, in Lean's
    order.

    The pointer fields of a block come first. If the constructor has unboxed
    fields, the block is a mixed block whose value prefix is the pointer fields.
    Its flat suffix contains the word-sized scalars followed by the other
    scalars, in order of their byte offsets in Lean's layout. *)

(** A constructor, as described in the LCNF file. *)
type t = Lcnf.ctor

(** The number of the constructor. This is the value of its immediate, or the
    tag of its blocks. *)
val tag : t -> int

(** The index of the constructor among all constructors of its type, in Lean's
    order. *)
val cidx : t -> int

(** The name of the constructor. *)
val name : t -> Lcnf.Name.t

(** Whether the constructor's values are blocks, that is whether it has fields.
*)
val is_block : t -> bool

(** Whether the constructor has unboxed fields. *)
val has_scalars : t -> bool

(** The number of fields that precede the scalar area (see
    {!Lcnf.ctor_scalar_base}). This is the index of the first field of that
    area. *)
val scalar_base : t -> int

(** The shape of the block, for a constructor with unboxed fields. *)
val mixed_shape : t -> Flambda_kind.Mixed_block_shape.t option

(** The field holding the scalar at byte [offset] of the scalar area, and its
    type. *)
val scalar_field : t -> offset:int -> (int * Lcnf.ty) option
