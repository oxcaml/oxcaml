(******************************************************************************
 *                             flambda-backend                                *
 *                          Ryan Tjoa, Jane Street                            *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 Jane Street Group LLC                                   *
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

module Byte_count = struct
  type t = int

  let on_64_bit_arch t = t

  let zero = 0

  let is_zero = Int.equal 0

  let add = Int.add
end

type t =
  { value : int;
    flat : int
  }

let zero = { value = 0; flat = 0 }

let add { value; flat } { value = value'; flat = flat' } =
  { value = value + value'; flat = flat + flat' }

let rec count (el : _ Lambda.mixed_block_element) : t =
  match el with
  | Value _ -> { value = 8; flat = 0 }
  | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64 | Word
  | Untagged_immediate ->
    (* In a record, bits8/bits16/bits32/float32 aren't packed tightly *)
    { value = 0; flat = 8 }
  | Vec128 -> { value = 0; flat = 16 }
  | Vec256 -> { value = 0; flat = 32 }
  | Vec512 -> { value = 0; flat = 64 }
  | Mask -> { value = 0; flat = 8 }
  | Void -> zero
  | Product layouts ->
    Array.fold_left (fun cts l -> add cts (count l)) zero layouts
  | Splice_variable _ ->
    Misc.fatal_error "Mixed_product_bytes_count: layout poly not supported"

let rec count_types_element (elt : Types.mixed_block_element) : t =
  match elt with
  | Scannable _ -> { value = 8; flat = 0 }
  | Float_boxed | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64 | Word
  | Untagged_immediate ->
    { value = 0; flat = 8 }
  | Vec128 -> { value = 0; flat = 16 }
  | Vec256 -> { value = 0; flat = 32 }
  | Vec512 -> { value = 0; flat = 64 }
  | Mask -> { value = 0; flat = 8 }
  | Product elts ->
    Array.fold_left (fun acc e -> add acc (count_types_element e)) zero elts
  | Void -> zero
  | Addressable elt ->
    (* CR box: This may have to be updated once addressability affects boxed
       representations *)
    count_types_element elt

let count_types_shape shape =
  Array.fold_left (fun acc elt -> add acc (count_types_element elt)) zero shape

let all_value { flat; _ } = Byte_count.is_zero flat

let shape_is_all_value shape = all_value (count (Product shape))

let size_in_words t =
  Byte_count.on_64_bit_arch (Byte_count.add t.value t.flat) / 8

module Wrt_path = struct
  type nonrec t =
    { here : t;
      left : t;
      right : t
    }

  let zero = { here = zero; left = zero; right = zero }

  let add { here; left; right } { here = here'; left = left'; right = right' } =
    { here = add here here'; left = add left left'; right = add right right' }

  let rec count_wrt_path (el : _ Lambda.mixed_block_element) path =
    match path with
    | [] -> { zero with here = count el }
    | i :: path_rest -> (
      match el with
      | Product shape -> count_shape_wrt_path shape i path_rest
      | Value _ | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16 | Bits32
      | Bits64 | Word | Vec128 | Vec256 | Vec512 | Mask | Untagged_immediate
      | Void ->
        Misc.fatal_error "Mixed_product_bytes_wrt_path: bad mixed block path"
      | Splice_variable _ ->
        Misc.fatal_error
          "Mixed_product_bytes_wrt_path: layout poly not supported")

  and count_shape_wrt_path (shape : Lambda.mixed_block_shape) pos path =
    let _, totals =
      Array.fold_left
        (fun (i, totals) el ->
          ( i + 1,
            add totals
              (if i = pos
               then count_wrt_path el path
               else if i < pos
               then { zero with left = count el }
               else { zero with right = count el }) ))
        (0, zero) shape
    in
    totals

  let count = count_wrt_path

  let count_shape = count_shape_wrt_path

  let all { here; left; right } =
    let value = Byte_count.(add (add here.value left.value) right.value) in
    let flat = Byte_count.(add (add here.flat left.flat) right.flat) in
    { value; flat }

  let offset_bytes { here = _; left; right = _ } =
    Byte_count.add left.value left.flat
end
