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
    let array : Lean_array.t = Obj.obj source in
    let elements =
      Lean_array.init (Lean_array.size array) (Lean_array.get array)
    in
    copy (Obj.repr elements);
    let buffer = Lean_array.buffer elements in
    fields state buffer ~into:buffer ~first:0
      ~last:(Lean_array.size elements - 1)
  | Byte_array ->
    let bytes : Lean_sarray.Byte_array.t = Obj.obj source in
    let buffer = Lean_sarray.Byte_array.buffer bytes in
    copy
      (Obj.repr
         (Lean_sarray.Byte_array.of_buffer
            (Bytes.sub buffer 0 (Lean_sarray.size bytes))))
  | Float_array ->
    let floats : Lean_sarray.Float_array.t = Obj.obj source in
    let buffer = Lean_sarray.Float_array.buffer floats in
    copy
      (Obj.repr
         (Lean_sarray.Float_array.of_buffer
            (Float.Array.sub buffer 0 (Lean_sarray.size floats))))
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

(* Lean's [ShareCommon.shareCommon], after [sharecommon_quick_fn] in Lean's
   [runtime/sharecommon.cpp]: the value with every two equal subterms made the
   same block.

   As in Lean, constructors, arrays, scalar arrays, strings and numbers are
   shared, and a closure, a thunk, a task, a reference or whatever stands for an
   external object is kept as it is and not looked into. Blocks are visited from
   the leaves up; one whose subterms are shared is looked for among those
   already found, by its header, its subterms compared with [==] and its other
   contents.

   Lean always makes a new constructor or array. Here a block whose subterms are
   unchanged stands for itself: nothing tells a constructor from an object of
   the runtime that has no mark (a handle, a child process) and that must stay
   the object it is, and such an object always holds something that is kept, so
   never equals another. A promise is kept for the same reason as in
   [refuse_promise]: its task could be held by a constructor that looks the
   same. *)

type shape =
  | Kept
  | Leaf  (** A string or a boxed number. *)
  | Bytes
  | Floats
  | Elements  (** A Lean array. *)
  | Fields  (** A constructor. *)

(** What stands for a block, and a number that stands for it in hashes: the
    collector moves blocks. *)
type shared =
  { result : Obj.t;
    id : int;
    shape : shape
  }

type sharing =
  { known : shared Lean_identity.Map.t;
    found : (int, shared) Hashtbl.t;
        (** What stands for itself, by the hash of its contents. *)
    mutable next_id : int;
    mutable pending : Obj.t list;
    mutable subterms : Obj.t array
        (** What stands for the fields of the block being looked at. *)
  }

let shape block =
  let tag = Obj.tag block in
  if tag = 0
  then
    let scannable = Lean_share.scannable_fields block in
    if Obj.size block = 0
    then Kept
    else if scannable = 0 || scannable > 8
    then Fields
    else
      match Lean_mark.kind (Lean_mark.find (Obj.field block 0)) with
      | Array -> Elements
      | Byte_array -> Bytes
      | Float_array -> Floats
      | Ref | Thunk | Task -> Kept
      | Nothing ->
        if
          Obj.size block = 1
          && scannable = 1
          && is_unfinished_task (Obj.field block 0)
        then Kept
        else Fields
  else if
    tag = Obj.string_tag || tag = Obj.double_tag || tag = Obj.double_array_tag
    || (tag = Obj.custom_tag && is_number block)
  then Leaf
  else if
    tag >= Obj.no_scan_tag || tag = Obj.closure_tag || tag = Obj.infix_tag
    || tag = Obj.cont_tag || tag = Obj.lazy_tag || tag = Obj.forward_tag
    || tag = Obj.forcing_tag || tag = Obj.object_tag
  then Kept
  else Fields

let[@inline] mix hash x =
  let hash = (hash + x) * 0x9E3779B97F4A7C1 in
  hash lxor (hash lsr 32)

let[@inline] word block i = Nativeint.to_int (Obj.raw_field block i)

let rec same_words a b ~first ~last =
  first > last
  || Nativeint.equal (Obj.raw_field a first) (Obj.raw_field b first)
     && same_words a b ~first:(first + 1) ~last

let hash_words hash block ~first ~last =
  let hash = ref hash in
  for i = first to last do
    hash := mix !hash (word block i)
  done;
  !hash

(** The bits of a boxed number: those of 32 bits leave the rest of their word
    unset. *)
let number_bits number =
  let narrow =
    List.exists
      (Nativeint.equal (Obj.raw_field number 0))
      [Obj.raw_field (Obj.repr 0l) 0; Obj.raw_field (Obj.repr 0.s) 0]
  in
  let bits = Obj.raw_field number 1 in
  if narrow then Nativeint.logand bits 0xFFFF_FFFFn else bits

let float_bits floats i = Int64.bits_of_float (Float.Array.get floats i)

let rec same_elements size same i =
  i >= size || (same i && same_elements size same (i + 1))

let hash_leaf leaf =
  let tag = Obj.tag leaf in
  if tag = Obj.string_tag
  then Hashtbl.hash (Obj.obj leaf : string)
  else if tag = Obj.custom_tag
  then mix (word leaf 0) (Nativeint.to_int (number_bits leaf))
  else hash_words tag leaf ~first:0 ~last:(Obj.size leaf - 1)

let same_leaf a b =
  let tag = Obj.tag a in
  tag = Obj.tag b
  &&
  if tag = Obj.string_tag
  then String.equal (Obj.obj a) (Obj.obj b)
  else if tag = Obj.custom_tag
  then
    Nativeint.equal (Obj.raw_field a 0) (Obj.raw_field b 0)
    && Nativeint.equal (number_bits a) (number_bits b)
  else Obj.size a = Obj.size b && same_words a b ~first:0 ~last:(Obj.size a - 1)

let hash_bytes (bytes : Lean_sarray.Byte_array.t) =
  let buffer = Lean_sarray.Byte_array.buffer bytes in
  Hashtbl.hash (Bytes.sub_string buffer 0 (Lean_sarray.size bytes))

let same_bytes (a : Lean_sarray.Byte_array.t) (b : Lean_sarray.Byte_array.t) =
  let size = Lean_sarray.size a in
  let a = Lean_sarray.Byte_array.buffer a in
  let b' = Lean_sarray.Byte_array.buffer b in
  size = Lean_sarray.size b
  && same_elements size (fun i -> Char.equal (Bytes.get a i) (Bytes.get b' i)) 0

let hash_floats (floats : Lean_sarray.Float_array.t) =
  let buffer = Lean_sarray.Float_array.buffer floats in
  let hash = ref 0 in
  for i = 0 to Lean_sarray.size floats - 1 do
    hash := mix !hash (Int64.to_int (float_bits buffer i))
  done;
  !hash

let same_floats (a : Lean_sarray.Float_array.t) (b : Lean_sarray.Float_array.t)
    =
  let size = Lean_sarray.size a in
  let a = Lean_sarray.Float_array.buffer a in
  let b' = Lean_sarray.Float_array.buffer b in
  size = Lean_sarray.size b
  && same_elements size
       (fun i -> Int64.equal (float_bits a i) (float_bits b' i))
       0

let fresh_id sharing =
  let id = sharing.next_id in
  sharing.next_id <- id + 1;
  id

(** Records what stands for [source], which is [candidate] unless something with
    the same contents has been found already. *)
let stand_for sharing source shape ~hash ~same candidate =
  let hash = mix hash (Hashtbl.hash shape) land max_int in
  let shared =
    match
      List.find_opt
        (fun shared -> shared.shape == shape && same shared.result)
        (Hashtbl.find_all sharing.found hash)
    with
    | Some shared -> shared
    | None ->
      let shared = { result = candidate (); id = fresh_id sharing; shape } in
      Hashtbl.add sharing.found hash shared;
      shared
  in
  Lean_identity.Map.add sharing.known source shared;
  shared

(** What stands for [block], unless that depends on its subterms. *)
let without_subterms sharing block =
  match Lean_identity.Map.find sharing.known block with
  | Some _ as known -> known
  | None -> (
    let itself () = block in
    match shape block with
    | Fields | Elements -> None
    | Kept ->
      let shared = { result = block; id = fresh_id sharing; shape = Kept } in
      Lean_identity.Map.add sharing.known block shared;
      Some shared
    | Leaf ->
      Some
        (stand_for sharing block Leaf ~hash:(hash_leaf block)
           ~same:(same_leaf block) itself)
    | Bytes ->
      let bytes = Obj.obj block in
      Some
        (stand_for sharing block Bytes ~hash:(hash_bytes bytes)
           ~same:(fun other -> same_bytes bytes (Obj.obj other))
           itself)
    | Floats ->
      let floats = Obj.obj block in
      Some
        (stand_for sharing block Floats ~hash:(hash_floats floats)
           ~same:(fun other -> same_floats floats (Obj.obj other))
           itself))

(** Puts what stands for each of the [count] subterms of a block in [subterms],
    or leaves for later those of which that is not known yet. Returns a hash of
    them and whether any differs from the subterm. *)
let subterms sharing ~count subterm ~hash =
  if count > Array.length sharing.subterms
  then sharing.subterms <- Array.make (2 * count) (Obj.repr 0);
  let hash = ref hash in
  let ready = ref true in
  let changed = ref false in
  for i = 0 to count - 1 do
    let value = subterm i in
    if Obj.is_int value
    then (
      sharing.subterms.(i) <- value;
      hash := mix !hash (2 * (Obj.obj value : int)))
    else
      match without_subterms sharing value with
      | Some shared ->
        sharing.subterms.(i) <- shared.result;
        if shared.result != value then changed := true;
        hash := mix !hash ((2 * shared.id) + 1)
      | None ->
        sharing.pending <- value :: sharing.pending;
        ready := false
  done;
  !ready, !hash, !changed

(** Finds what stands for [source], an array or a constructor, if what stands
    for each of its subterms is known. *)
let share_block sharing source =
  let same_subterms count subterm =
    same_elements count (fun i -> subterm i == sharing.subterms.(i)) 0
  in
  match shape source with
  | Kept | Leaf | Bytes | Floats -> true
  | Elements ->
    let array : Lean_array.t = Obj.obj source in
    let size = Lean_array.size array in
    let ready, hash, changed =
      subterms sharing ~count:size (Lean_array.get array) ~hash:size
    in
    if ready
    then
      ignore
        (stand_for sharing source Elements ~hash
           ~same:(fun other ->
             let other : Lean_array.t = Obj.obj other in
             Lean_array.size other = size
             && same_subterms size (Lean_array.get other))
           (fun () ->
             if changed
             then
               Obj.repr (Lean_array.init size (fun i -> sharing.subterms.(i)))
             else source)
          : shared);
    ready
  | Fields ->
    let size = Obj.size source in
    let scannable = Lean_share.scannable_fields source in
    let ready, hash, changed =
      subterms sharing ~count:scannable (Obj.field source)
        ~hash:(mix (Obj.tag source) size)
    in
    if ready
    then
      ignore
        (stand_for sharing source Fields
           ~hash:(hash_words hash source ~first:scannable ~last:(size - 1))
           ~same:(fun other ->
             Obj.tag other = Obj.tag source
             && Obj.size other = size
             && Lean_share.scannable_fields other = scannable
             && same_subterms scannable (Obj.field other)
             && same_words other source ~first:scannable ~last:(size - 1))
           (fun () ->
             if changed
             then (
               let copy = Obj.dup source in
               for i = 0 to scannable - 1 do
                 Obj.set_field copy i sharing.subterms.(i)
               done;
               copy)
             else source)
          : shared);
    ready

let rec share_pending sharing =
  match sharing.pending with
  | [] -> ()
  | source :: pending ->
    (match Lean_identity.Map.find sharing.known source with
    | Some _ -> sharing.pending <- pending
    | None -> if share_block sharing source then sharing.pending <- pending);
    share_pending sharing

let share_common (value : Obj.t) : Obj.t =
  if not (Obj.is_block value)
  then value
  else
    let sharing =
      { known = Lean_identity.Map.create ();
        found = Hashtbl.create 64;
        next_id = 0;
        pending = [value];
        subterms = [||]
      }
    in
    share_pending sharing;
    match Lean_identity.Map.find sharing.known value with
    | Some shared -> shared.result
    | None -> value
