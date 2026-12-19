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

(** Lean arrays: persistent vectors (see [lean_vector.ml]) whose leaves are
    blocks of up to 32 values. *)

(* The leaves are treated as arrays of a type that is declared not to be
   [float], so that reading or writing a field does not first check whether the
   block is an array of unboxed floats. A leaf is never such an array. A float
   element is boxed, and the leaves are created with tag 0 by functions that do
   not inspect the elements. ([Array.make] and [Array.init] would create an
   array of unboxed floats if given a boxed float.) *)
type slot : value mod non_float

external slot : Lean_value.t -> slot @@ portable = "%identity"

external value : slot -> Lean_value.t @@ portable = "%identity"

module Leaf = struct
  type t = slot array

  type element = Lean_value.t

  let bits = 5

  let mark = Lean_mark.array

  let empty () : t = [||]

  let length = Array.length

  let[@inline] unsafe_get (leaf : t) index =
    value (Array.unsafe_get leaf index)

  (* The fields are initialised with an immediate, so the result is a block with
     tag 0. *)
  let create length : t =
    Array.make length (slot (Lean_value.unsafe_from_obj (Obj.repr 0)))

  let make length element =
    let leaf = create length in
    Array.fill leaf 0 length (slot element);
    leaf

  let sub : t -> int -> int -> t = Array.sub

  let[@inline] snoc (leaf : t) element = Array.append leaf [| slot element |]

  let[@inline] unsafe_set (leaf : t) index element =
    Array.unsafe_set leaf index (slot element)

  let blit : t -> int -> t -> int -> int -> unit = Array.blit
end

module Vector = Lean_vector.Make (Leaf)

type t = Vector.t

let create ~capacity:_ = Vector.empty ()

let make = Vector.make

let init = Vector.init

let size : t -> int = Lean_vector.size

let get = Vector.get

let set = Vector.set

let swap = Vector.swap

let push = Vector.push

let pop = Vector.pop

let of_list list =
  let buffer = Leaf.create (List.length list) in
  List.iteri (Leaf.unsafe_set buffer) list;
  Vector.of_buffer buffer

let to_list t =
  let buffer = Vector.to_buffer t in
  let rec go i acc =
    if i < 0 then acc else go (i - 1) (Leaf.unsafe_get buffer i :: acc)
  in
  go (size t - 1) []

let copy t = Vector.of_buffer (Vector.to_buffer t)

let iter_leaves t f = Vector.iter_leaves t (fun leaf -> f (Obj.repr leaf))
