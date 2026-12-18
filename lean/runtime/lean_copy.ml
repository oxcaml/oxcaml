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

(** Lean's [Runtime.deepCopy], after [lean_runtime_deep_copy] in Lean's
    [runtime/io.cpp]: a copy of everything reachable from a value, which has no
    block in common with it and the same sharing within.

    As in Lean, constructors, arrays, strings, numbers and closures are copied,
    with the code of a closure left where it is; a thunk or a task is copied
    once it has its value, as one made from that value; references and whatever
    stands for an external object (channels, locks and so on) are refused. The
    copy of an object of the runtime is never marked as shared (see
    [Lean_share]): only the calling domain can reach it.

    Lean objects carry their kind in their header. Here a promise is a record of
    its task, which nothing tells apart from a constructor with one field: it is
    copied as one, which is right, but see [refuse_promise]. *)

exception Cannot_copy of string

(** The fields that are to hold the copy of a thunk or a task whose value is
    being copied: it is made once its value has been, and these are the edges
    back to it from within the value. *)
type pending = { mutable back_edges : (Obj.t * int) list }

type item =
  | Copy of
      { source : Obj.t;
        into : Obj.t;
        index : int
      }  (** Put the copy of [source] in a field, which holds [source] now. *)
  | Wrap of
      { source : Obj.t;
        value : Obj.t;
        wrap : Obj.t -> Obj.t;
        into : Obj.t;
        index : int;
        pending : pending
      }
      (** The same, for a thunk or a task: the copy is [wrap] of the only field
          of [value], once that has been copied. *)

type state =
  { copies : Obj.t Lean_identity.Map.t;
    pending : pending Lean_identity.Map.t;
    mutable todo : item list
  }

let[@inline] later state source ~into ~index =
  if Obj.is_block source
  then state.todo <- Copy { source; into; index } :: state.todo

(** The last field is copied first, as in Lean: if two fields hold something
    that cannot be copied, the error is about the last. *)
let fields state source ~into ~first ~last =
  for index = first to last do
    later state (Obj.field source index) ~into ~index
  done

(** A copy of [source] with the same header, to hold the copies of its fields
    from [first] on. *)
let duplicate state source ~first ~last =
  let copy = Obj.dup source in
  Lean_identity.Map.add state.copies source copy;
  fields state source ~into:copy ~first ~last;
  copy

(* Boxed numbers are custom blocks, as are channels and other things that cannot
   be copied; the first word of a custom block says which it is. *)
let numbers =
  List.map
    (fun number -> Obj.raw_field number 0)
    [Obj.repr 0L; Obj.repr 0n; Obj.repr 0l; Obj.repr 0.s]

let is_number custom =
  let operations = Obj.raw_field custom 0 in
  List.exists (Nativeint.equal operations) numbers

let external_object () = raise (Cannot_copy "external objects cannot be copied")

let unfinished_task () = raise (Cannot_copy "only finished Tasks can be copied")

let task_value (task : Obj.t Lean_task.t) =
  if not (Lean_task.finished task) then unfinished_task ();
  match Lean_task.result task with
  | value -> value
  | exception _ -> unfinished_task ()

let is_unfinished_task value =
  Obj.is_block value
  && Obj.tag value = 0
  && Lean_share.scannable_fields value > 0
  &&
  match Lean_mark.kind (Lean_mark.find (Obj.field value 0)) with
  | Task -> not (Lean_task.finished (Obj.obj value : Obj.t Lean_task.t))
  | Array | Byte_array | Float_array | Ref | Thunk | Nothing -> false

(** Lean has its own message for a promise that is not resolved. A block of one
    field that holds an unfinished task is taken to be one. *)
let refuse_promise block ~scannable =
  if
    Obj.tag block = 0
    && Obj.size block = 1
    && scannable = 1
    && is_unfinished_task (Obj.field block 0)
  then raise (Cannot_copy "only resolved Promises can be copied")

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

let plain_block state source ~into ~index =
  let scannable = Lean_share.scannable_fields source in
  refuse_promise source ~scannable;
  Obj.set_field into index
    (duplicate state source ~first:0 ~last:(scannable - 1))

let marked_object state source (mark : Lean_mark.t) ~into ~index =
  let copy copy =
    Lean_identity.Map.add state.copies source copy;
    Obj.set_field into index copy
  in
  match Lean_mark.kind mark with
  | Nothing -> plain_block state source ~into ~index
  | Array ->
    let elements = Lean_array.copy (Obj.obj source) in
    copy (Obj.repr elements);
    Lean_array.iter_leaves elements (fun leaf ->
        fields state leaf ~into:leaf ~first:0 ~last:(Obj.size leaf - 1))
  | Byte_array ->
    let module B = Lean_sarray.Byte_array in
    copy (Obj.repr (B.of_buffer (B.to_buffer (Obj.obj source))))
  | Float_array ->
    let module F = Lean_sarray.Float_array in
    copy (Obj.repr (F.of_buffer (F.to_buffer (Obj.obj source))))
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
      ~into ~index

let tagged_zero state source ~into ~index =
  let scannable = Lean_share.scannable_fields source in
  if scannable = 0 || scannable > 8
  then plain_block state source ~into ~index
  else
    marked_object state source
      (Lean_mark.find (Obj.field source 0))
      ~into ~index

(** The copy of a closure shares its code, as in Lean, and whatever of its first
    fields is not a value; only its environment is copied. *)
let closure state source =
  match Lean_identity.Map.find state.copies source with
  | Some copy -> copy
  | None ->
    duplicate state source
      ~first:(Lean_share.start_of_environment source)
      ~last:(Obj.size source - 1)

let copy_block state source ~into ~index =
  let tag = Obj.tag source in
  if tag = Obj.infix_tag
  then
    (* A pointer into a set of closures: the same place in the copy. *)
    let copy = closure state (Lean_share.enclosing_closure source) in
    let offset = Obj.size source * (Sys.word_size / 8) in
    Obj.set_field into index (Obj.add_offset copy (Int32.of_int offset))
  else
    match Lean_identity.Map.find state.copies source with
    | Some copy -> Obj.set_field into index copy
    | None ->
      if tag = 0
      then tagged_zero state source ~into ~index
      else if tag = Obj.closure_tag
      then Obj.set_field into index (closure state source)
      else if
        tag = Obj.string_tag || tag = Obj.double_tag
        || tag = Obj.double_array_tag
        || (tag = Obj.custom_tag && is_number source)
      then (
        let copy = Obj.dup source in
        Lean_identity.Map.add state.copies source copy;
        Obj.set_field into index copy)
      else if
        tag >= Obj.no_scan_tag || tag = Obj.cont_tag || tag = Obj.lazy_tag
        || tag = Obj.forward_tag || tag = Obj.forcing_tag
        || tag = Obj.object_tag
      then external_object ()
      else plain_block state source ~into ~index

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

let copy (value : Obj.t) : (Obj.t, string) result =
  let root = Obj.repr (ref value) in
  let state =
    { copies = Lean_identity.Map.create ();
      pending = Lean_identity.Map.create ();
      todo = []
    }
  in
  later state value ~into:root ~index:0;
  match drain state with
  | () -> Ok (Obj.field root 0)
  | exception Cannot_copy message -> Error message
