(******************************************************************************
 *                                   OxCaml                                   *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                             Apache License 2.0                             *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Parts of this file are derived from Lean 4, which is                       *
 * Copyright (c) Microsoft Corporation, Lean FRO, LLC, Amazon.com, Inc. or    *
 * its affiliates, and other contributors, and is released under the Apache   *
 * License, Version 2.0. Those parts have been modified.                      *
 *                                                                            *
 * Licensed under the Apache License, Version 2.0 (the "License"); you may    *
 * not use this file except in compliance with the License. You may obtain a  *
 * copy of the License in the file LICENSE in this directory, or at           *
 *                                                                            *
 *     http://www.apache.org/licenses/LICENSE-2.0                             *
 *                                                                            *
 * Unless required by applicable law or agreed to in writing, software        *
 * distributed under the License is distributed on an "AS IS" BASIS, WITHOUT  *
 * WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the   *
 * License for the specific language governing permissions and limitations    *
 * under the License.                                                         *
 ******************************************************************************)

(** Lean's [Runtime.deepCopy], modelled on [lean_runtime_deep_copy] in Lean's
    [runtime/io.cpp]. Returns a copy of everything reachable from a value. The
    copy preserves the internal sharing of the original and has no block in
    common with it, except in the case described for [pending].

    As in Lean, constructors, arrays, strings, numbers and closures are copied,
    but the code of a closure is not. A thunk or a task can be copied once it
    has a value, and its copy is a new thunk or task created from the copy of
    that value. References and the values that represent external objects, such
    as channels and locks, are rejected.

    Lean objects record their kind in their header. Here a promise is a record
    containing its task, which cannot be distinguished from a constructor with
    one field. A promise is therefore copied as a constructor, which is correct,
    but see [Lean_block.Promise]. *)

exception Cannot_copy of string

(** The fields that are to receive the copy of a thunk or task whose value is
    being copied. The copy can only be created once the value has been copied.
    These fields are the edges back to the thunk or task from its value.

    One kind of edge is not replaced by the copy. If the value of a second thunk
    or task is the first one itself, the field is the temporary block that
    contains the value of the second one (see [wrapped]). The copy of the second
    one is created from that block before the copy of the first one exists, and
    therefore contains the original of the first. *)
type pending = { mutable back_edges : (Obj.t * int) list }

type item =
  | Copy of
      { source : Obj.t;
        into : Obj.t;
        index : int
      }  (** Put the copy of [source] in a field that now contains [source]. *)
  | Wrap of
      { source : Obj.t;
        value : Obj.t;
        wrap : Obj.t -> Obj.t;
        into : Obj.t;
        index : int;
        pending : pending
      }
      (** As [Copy], for a thunk or task. The copy is [wrap] applied to the only
          field of [value], once that field has been copied. *)

type state =
  { copies : Obj.t Lean_identity.Map.t;
    pending : pending Lean_identity.Map.t;
    mutable todo : item list
  }

let[@inline] later state source ~into ~index =
  if Obj.is_block source
  then state.todo <- Copy { source; into; index } :: state.todo

(** As in Lean, the last field is copied first. If two fields contain something
    that cannot be copied, the error therefore concerns the last of them. This
    does not hold for the values captured by a closure. Lean copies the value
    captured last first. Here the fields are those of the environment of the
    closure, and their order is chosen by OxCaml. *)
let fields state source ~into ~first ~last =
  for index = first to last do
    later state (Obj.field source index) ~into ~index
  done

(** A copy of [source] with the same header, whose fields from [first] onwards
    are to receive the copies of those of [source]. *)
let duplicate state source ~first ~last =
  let copy = Obj.dup source in
  Lean_identity.Map.add state.copies source copy;
  fields state source ~into:copy ~first ~last;
  copy

let external_object () = raise (Cannot_copy "external objects cannot be copied")

let unfinished_task () = raise (Cannot_copy "only finished Tasks can be copied")

(* A task that failed has no value, and is rejected with the message for a task
   that has not finished. [Lean_task.result] raises the exception of a task that
   failed, which can be any exception. *)
let task_value (task : Lean_value.t Lean_task.t) =
  if not (Lean_task.finished task) then unfinished_task ();
  match Lean_task.result task with
  | value -> Lean_value.to_obj value
  | exception _ -> unfinished_task ()

let wrapped state source value wrap ~into ~index =
  match Lean_identity.Map.find state.pending source with
  | Some pending -> pending.back_edges <- (into, index) :: pending.back_edges
  | None ->
    let pending = { back_edges = [] } in
    Lean_identity.Map.add state.pending source pending;
    let value = Obj.repr (ref value) in
    state.todo
      <- Wrap { source; value; wrap; into; index; pending } :: state.todo;
    later state (Obj.field value 0) ~into:value ~index:0

(** As in Lean, the copy of a closure shares its code with the original. The
    fields before the environment, which are not values, are kept unchanged.
    Only the environment is copied. *)
let closure state source =
  match Lean_identity.Map.find state.copies source with
  | Some copy -> copy
  | None ->
    duplicate state source
      ~first:(Lean_block.start_of_environment source)
      ~last:(Obj.size source - 1)

let copy_block state source ~into ~index =
  (* An [Infix] pointer is never in [state.copies]. *)
  match Lean_identity.Map.find state.copies source with
  | Some copy -> Obj.set_field into index copy
  | None -> (
    let copied copy =
      Lean_identity.Map.add state.copies source copy;
      Obj.set_field into index copy
    in
    match Lean_block.classify source with
    | Constructor ->
      let scannable = Lean_block.scannable_fields source in
      Obj.set_field into index
        (duplicate state source ~first:0 ~last:(scannable - 1))
    | Promise ->
      (* Lean has a specific message for a promise that has not been
         resolved. *)
      raise (Cannot_copy "only resolved Promises can be copied")
    | Closure -> Obj.set_field into index (closure state source)
    | Infix ->
      (* A pointer into a set of closures becomes a pointer to the same place in
         the copy of the set. *)
      let copy = closure state (Lean_block.enclosing_closure source) in
      let offset = Obj.size source * (Sys.word_size / 8) in
      Obj.set_field into index (Obj.add_offset copy (Int32.of_int offset))
    | Leaf -> copied (Obj.dup source)
    | External -> external_object ()
    | Array ->
      let elements = Lean_array.copy (Obj.obj source) in
      copied (Obj.repr elements);
      Lean_array.iter_leaves elements (fun leaf ->
          fields state leaf ~into:leaf ~first:0 ~last:(Obj.size leaf - 1))
    | Byte_array ->
      let module B = Lean_sarray.Byte_array in
      copied (Obj.repr (B.of_buffer (B.to_buffer (Obj.obj source))))
    | Float_array ->
      let module F = Lean_sarray.Float_array in
      copied (Obj.repr (F.of_buffer (F.to_buffer (Obj.obj source))))
    | Ref -> raise (Cannot_copy "Refs cannot be copied")
    | Thunk -> (
      let thunk : Obj.t Lean_thunk.t = Obj.obj source in
      match Lean_thunk.evaluated thunk with
      | Some value ->
        wrapped state source value
          (fun value -> Obj.repr (Lean_thunk.pure value))
          ~into ~index
      | None -> raise (Cannot_copy "only evaluated Thunks can be copied"))
    | Task ->
      wrapped state source
        (task_value (Obj.obj source))
        (fun value -> Obj.repr (Lean_task.pure value))
        ~into ~index)

let rec drain state =
  match state.todo with
  | [] -> ()
  | item :: todo ->
    state.todo <- todo;
    (match item with
    | Copy { source; into; index } -> copy_block state source ~into ~index
    | Wrap { source; value; wrap; into; index; pending } ->
      let copy = wrap (Obj.field value 0) in
      Lean_identity.Map.add state.copies source copy;
      Obj.set_field into index copy;
      List.iter
        (fun (into, index) -> Obj.set_field into index copy)
        pending.back_edges);
    drain state

let copy (value : Lean_value.t) : (Lean_value.t, string) result =
  let value = Lean_value.to_obj value in
  let root = Obj.repr (ref value) in
  let state =
    { copies = Lean_identity.Map.create ();
      pending = Lean_identity.Map.create ();
      todo = []
    }
  in
  later state value ~into:root ~index:0;
  match drain state with
  | () -> Ok (Lean_value.unsafe_from_obj (Obj.field root 0))
  | exception Cannot_copy message -> Error message
