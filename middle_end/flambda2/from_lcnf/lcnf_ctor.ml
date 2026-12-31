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

module K = Flambda_kind
module Int = Numbers.Int

type t = Lcnf.ctor

let tag (ctor : t) = ctor.number

let cidx (ctor : t) = ctor.cidx

let name (ctor : t) = ctor.ctor_name

let is_block = Lcnf.ctor_has_fields

let has_scalars = Lcnf.ctor_has_scalars

let scalar_base = Lcnf.ctor_scalar_base

let unboxed_field_types (ctor : t) : Lcnf.ty list =
  List.init ctor.usize (fun _ : Lcnf.ty -> Usize) @ List.map snd ctor.scalars

let mixed_shape (ctor : t) =
  match unboxed_field_types ctor with
  | [] -> None
  | _ :: _ as types ->
    Some
      (K.Mixed_block_shape.from_prefix_size_and_suffix_elements ctor.size
         (List.map Lcnf_types.flat_suffix_element types))

let scalar_field (ctor : t) ~offset =
  let rec find index = function
    | [] -> None
    | (offset', ty) :: rest ->
      if Int.equal offset offset'
      then Some (index, ty)
      else find (index + 1) rest
  in
  find (scalar_base ctor) ctor.scalars
