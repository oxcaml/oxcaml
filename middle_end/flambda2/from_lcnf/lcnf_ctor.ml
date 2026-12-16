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

module L = Lcnf
module K = Flambda_kind
module Int = Numbers.Int

type t =
  { layout : L.ctor;
    tag : int
  }

let is_block (ctor : L.ctor) = ctor.size > 0 || ctor.usize > 0 || ctor.ssize > 0

let tag (ctors : L.ctor list) (ctor : L.ctor) =
  let same_kind_before (other : L.ctor) =
    other.cidx < ctor.cidx && Bool.equal (is_block other) (is_block ctor)
  in
  List.length (List.filter same_kind_before ctors)

let number (inductive : L.inductive) =
  List.map
    (fun layout -> { layout; tag = tag inductive.ctors layout })
    inductive.ctors

let sorted_scalars (ctor : L.ctor) =
  List.sort
    (fun (offset1, _) (offset2, _) -> Int.compare offset1 offset2)
    ctor.scalars

let unboxed_field_types (ctor : L.ctor) : L.ty list =
  List.init ctor.usize (fun _ : L.ty -> Usize)
  @ List.map snd (sorted_scalars ctor)

let mixed_shape (ctor : L.ctor) =
  match unboxed_field_types ctor with
  | [] -> None
  | _ :: _ as types ->
    Some
      (K.Mixed_block_shape.from_prefix_size_and_suffix_elements ctor.size
         (List.map Lcnf_types.flat_suffix_element types))

let scalar_field (ctor : L.ctor) ~offset =
  let rec find index = function
    | [] -> None
    | (offset', ty) :: rest ->
      if Int.equal offset offset'
      then Some (index, ty)
      else find (index + 1) rest
  in
  find (ctor.size + ctor.usize) (sorted_scalars ctor)
