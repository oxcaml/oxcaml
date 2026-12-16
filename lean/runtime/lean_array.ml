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

(** Lean arrays.

    Lean updates an array in place when its reference count says that nothing
    else refers to it, and copies it otherwise. There are no reference counts
    here. Instead an update always happens in place, and the array that was
    updated becomes a description of how it differs from the result. Such an
    array is turned back into a real one, by copying, when it is next used. An
    array that is used linearly is therefore never copied, and one that is not
    is copied about as often as Lean would copy it.

    An array that several domains can reach is marked as shared by
    [Lean_share], which is what makes it safe to use from them: it has a
    buffer of its own from then on and is never again updated in place, so
    nothing of it is written after it is marked. An array that is not marked
    belongs to one domain. *)

type t =
  { mutable mark : Lean_mark.t;
        (** The first field, where [Lean_share] looks for it. *)
    mutable buffer : Obj.t;
        (** The elements, in a block that may be longer than the array. Only
            meaningful in a [Root]. *)
    size : int;
    mutable updates : int;
        (** How many times the buffer has been updated in place since it was
            last copied. *)
    mutable link : link
  }

and link =
  | Root
  | Differs of
      { difference : difference;
        from : t
      }

(** How an array differs from the array made from it. *)
and difference =
  | Element of
      { index : int;
        value : Obj.t
      }
  | Shorter  (** Lacks the last element. *)
  | Longer of Obj.t  (** Has one more element. *)

(* These are functions so that what uses them is portable: a value of type
   [Obj.t] defined here would not be. *)
let[@inline] no_elements () = Obj.repr [||]

let[@inline] unused () = Obj.repr 0

let new_buffer capacity =
  if capacity = 0 then no_elements () else Obj.new_block 0 capacity

let copy_buffer buffer ~size ~capacity =
  let copy = new_buffer capacity in
  for i = 0 to size - 1 do
    Obj.set_field copy i (Obj.field buffer i)
  done;
  copy

let root buffer ~size ~updates =
  { mark = Lean_mark.array_local; buffer; size; updates; link = Root }

let create ~capacity = root (new_buffer capacity) ~size:0 ~updates:0

let[@inline] size t = t.size

(** Gives [t], which is not a root, a buffer of its own. *)
let[@inline never] detach t =
  let rec find node differences capacity =
    match node.link with
    | Root -> node, differences, capacity
    | Differs { difference; from } ->
      find from
        ((node.size, difference) :: differences)
        (max capacity from.size)
  in
  let from, differences, capacity = find t [] t.size in
  let buffer = copy_buffer from.buffer ~size:from.size ~capacity in
  List.iter
    (fun (size, difference) ->
      match difference with
      | Element { index; value } -> Obj.set_field buffer index value
      | Shorter -> Obj.set_field buffer size (unused ())
      | Longer value -> Obj.set_field buffer (size - 1) value)
    differences;
  t.buffer <- buffer;
  t.updates <- 0;
  t.link <- Root

(** The buffer of [t], which becomes a root. *)
let[@inline] buffer t =
  (match t.link with Root -> () | Differs _ -> detach t);
  t.buffer

let[@inline] is_shared t = t.mark == Lean_mark.array_shared

(** Marks [t], which only the calling domain can reach, as shared. *)
let share t =
  ignore (buffer t : Obj.t);
  t.mark <- Lean_mark.array_shared

(** [index] must be less than the size. *)
let[@inline] get t index = Obj.field (buffer t) index

(** The buffer of [t] for updating in place, after which [t] must be made to
    differ from the result. Now and then the buffer is a copy instead, so that
    an array which stays alive does not keep alive an unbounded number of
    differences, and the buffer of a shared array always is; then [t] is
    left alone. *)
let[@inline] buffer_to_update t ~capacity =
  let buffer = buffer t in
  if capacity > Obj.size buffer
  then copy_buffer buffer ~size:t.size ~capacity:((2 * capacity) + 4), 0, false
  else if t.updates > t.size + 16 || is_shared t
  then copy_buffer buffer ~size:t.size ~capacity:(Obj.size buffer), 0, false
  else buffer, t.updates + 1, true

let[@inline] updated t buffer ~size ~updates ~in_place difference =
  let result = root buffer ~size ~updates in
  if in_place
  then (
    t.buffer <- no_elements ();
    t.link <- Differs { difference; from = result });
  result

(** [index] must be less than the size. *)
let set t index value =
  let buffer, updates, in_place = buffer_to_update t ~capacity:t.size in
  let old = Obj.field buffer index in
  Obj.set_field buffer index value;
  updated t buffer ~size:t.size ~updates ~in_place
    (Element { index; value = old })

let push t value =
  let buffer, updates, in_place = buffer_to_update t ~capacity:(t.size + 1) in
  Obj.set_field buffer t.size value;
  updated t buffer ~size:(t.size + 1) ~updates ~in_place Shorter

(** The array must not be empty. *)
let pop t =
  let buffer, updates, in_place = buffer_to_update t ~capacity:t.size in
  let last = t.size - 1 in
  let old = Obj.field buffer last in
  Obj.set_field buffer last (unused ());
  updated t buffer ~size:last ~updates ~in_place (Longer old)

let make size value =
  let buffer = new_buffer size in
  for i = 0 to size - 1 do
    Obj.set_field buffer i value
  done;
  root buffer ~size ~updates:0

let init size f =
  let buffer = new_buffer size in
  for i = 0 to size - 1 do
    Obj.set_field buffer i (f i)
  done;
  root buffer ~size ~updates:0

let of_list list =
  let size = List.length list in
  let buffer = new_buffer size in
  List.iteri (fun i value -> Obj.set_field buffer i value) list;
  root buffer ~size ~updates:0

let to_list t =
  let buffer = buffer t in
  let rec go i acc =
    if i < 0 then acc else go (i - 1) (Obj.field buffer i :: acc)
  in
  go (t.size - 1) []
