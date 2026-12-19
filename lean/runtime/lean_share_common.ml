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

(* Lean's [ShareCommon.shareCommon], modelled on [sharecommon_quick_fn] in
   Lean's [runtime/sharecommon.cpp]. Returns the value in which any two equal
   subterms are the same block.

   As in Lean, constructors, arrays, scalar arrays, strings and numbers are
   shared. Closures, thunks, tasks, references and the values that represent
   external objects are left unchanged and are not traversed. Blocks are visited
   from the leaves upwards. Once the subterms of a block have been shared, the
   block is looked up among the blocks already found, by comparing its header,
   its subterms (with [==]) and its other contents.

   Lean always allocates a new constructor or array. Here a block whose subterms
   are unchanged becomes its own representative, unless an equal block has
   already been found. The reason is that a constructor cannot be distinguished
   from an object of the runtime that has no mark (such as a handle or a child
   process), and such an object must keep its identity. Such an object always
   contains a value that is kept unchanged, and is therefore never equal to
   another object. A promise is kept unchanged for the same reason as in
   [Lean_copy.refuse_promise]: a constructor that contains the same task would
   look identical to it. *)

type shape =
  | Kept
  | Leaf  (** A string or a boxed number. *)
  | Bytes
  | Floats
  | Elements  (** A Lean array. *)
  | Fields  (** A constructor. *)

(** The representative of a block, and a number that identifies the
    representative in hashes, since the collector moves blocks. *)
type shared =
  { result : Obj.t;
    id : int;
    shape : shape
  }

type sharing =
  { known : shared Lean_identity.Map.t;
    found : (int, shared) Hashtbl.t;
        (** The representatives found so far, by the hash of their contents. *)
    mutable next_id : int;
    mutable pending : Obj.t list;
    mutable subterms : Obj.t array
        (** The representatives of the fields of the block being examined. *)
  }

(** Element [i] of an array, as a subterm. *)
let[@inline] array_element (array : Lean_array.t) i =
  Lean_value.to_obj (Lean_array.get array i)

(** An array of the first [size] subterms. *)
let make_array size (subterms : Obj.t array) =
  Obj.repr
    (Lean_array.init size (fun i -> Lean_value.unsafe_from_obj subterms.(i)))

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
          && Lean_copy.is_unfinished_task (Obj.field block 0)
        then Kept
        else Fields
  else if
    tag = Obj.string_tag || tag = Obj.double_tag || tag = Obj.double_array_tag
    || (tag = Obj.custom_tag && Lean_copy.is_number block)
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

(** The bits of a boxed number. A 32-bit number does not set the rest of its
    word. *)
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

(* Equal arrays have equal leaves, since every leaf but the last is full. *)
let hash_bytes (bytes : Lean_sarray.Byte_array.t) =
  let hash = ref (Lean_sarray.size bytes) in
  Lean_sarray.Byte_array.iter_leaves bytes (fun leaf ->
      hash := mix !hash (Hashtbl.hash leaf));
  !hash

(* Two arrays of the same size are equal if their leaves are equal pair by
   pair. *)
let same_bytes (a : Lean_sarray.Byte_array.t) (b : Lean_sarray.Byte_array.t) =
  Lean_sarray.size a = Lean_sarray.size b
  && Lean_sarray.Byte_array.compare_leaves a b (fun a b ~len:_ ->
         if Bytes.equal a b then 0 else 1)
     = 0

(* All 64 bits of a float are hashed, including the sign bit, which
   [Int64.to_int] drops. Arrays that differ only in signs are common. *)
let hash_floats (floats : Lean_sarray.Float_array.t) =
  let hash = ref 0 in
  Lean_sarray.Float_array.iter_leaves floats (fun leaf ->
      for i = 0 to Float.Array.length leaf - 1 do
        let bits = float_bits leaf i in
        hash := mix !hash (Int64.to_int bits);
        hash := mix !hash (Int64.to_int (Int64.shift_right_logical bits 32))
      done);
  !hash

let same_floats (a : Lean_sarray.Float_array.t) (b : Lean_sarray.Float_array.t)
    =
  Lean_sarray.size a = Lean_sarray.size b
  && Lean_sarray.Float_array.compare_leaves a b (fun a b ~len ->
         if
           same_elements len
             (fun i -> Int64.equal (float_bits a i) (float_bits b i))
             0
         then 0
         else 1)
     = 0

let fresh_id sharing =
  let id = sharing.next_id in
  sharing.next_id <- id + 1;
  id

(** Records the representative of [source]. This is the result of [candidate]
    unless a block with the same contents has already been found. *)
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

(** The representative of [block], which is recorded if necessary. The result is
    [None] if [block] is a constructor or an array whose representative is not
    yet known, because that representative depends on the subterms. *)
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

(** Stores the representative of each of the [count] subterms of a block in
    [sharing.subterms]. An immediate is its own representative. A subterm whose
    representative is not yet known is added to [sharing.pending]. Returns
    whether all the representatives were known, [hash] combined with the known
    representatives, and whether any of them is not physically equal to its
    subterm. *)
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

(** Finds the representative of [source], an array or a constructor, if the
    representatives of all its subterms are known. *)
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
      subterms sharing ~count:size (array_element array) ~hash:size
    in
    if ready
    then
      ignore
        (stand_for sharing source Elements ~hash
           ~same:(fun other ->
             let other : Lean_array.t = Obj.obj other in
             Lean_array.size other = size
             && same_subterms size (array_element other))
           (fun () ->
             if changed then make_array size sharing.subterms else source)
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

let share_common (value : Lean_value.t) : Lean_value.t =
  let block = Lean_value.to_obj value in
  if not (Obj.is_block block)
  then value
  else
    let sharing =
      { known = Lean_identity.Map.create ();
        found = Hashtbl.create 64;
        next_id = 0;
        pending = [block];
        subterms = [||]
      }
    in
    share_pending sharing;
    match Lean_identity.Map.find sharing.known block with
    | Some shared -> Lean_value.unsafe_from_obj shared.result
    | None -> value

(* Lean's [ShareCommon.State.shareCommon], modelled on [sharecommon_fn] in
   Lean's [runtime/sharecommon.cpp]. Blocks are also shared with those of the
   values given to earlier calls. The state is a map and a set that Lean code
   creates, and that are read and extended only by the Lean functions of a
   [factory]. The map is from each block already visited to its representative,
   by physical equality. The set contains the representatives, and finds the
   representative that is [equal] to a block.

   As in [share_common], a block whose subterms are unchanged becomes its own
   representative unless the set contains an equal block. *)

(** The number that [hash] uses for a subterm. An immediate is represented by
    its value. A block is represented by its identity, which does not change
    when the collector moves the block. *)
let identity subterm =
  if Obj.is_int subterm
  then 2 * (Obj.obj subterm : int)
  else (2 * Lean_identity.id subterm) + 1

let hash (block : Lean_value.t) : int =
  let block = Lean_value.to_obj block in
  if Obj.is_int block
  then (Obj.obj block : int)
  else
    match shape block with
    | Kept -> Lean_identity.id block
    | Leaf -> hash_leaf block
    | Bytes -> hash_bytes (Obj.obj block)
    | Floats -> hash_floats (Obj.obj block)
    | Elements ->
      let array : Lean_array.t = Obj.obj block in
      let size = Lean_array.size array in
      let hash = ref size in
      for i = 0 to size - 1 do
        hash := mix !hash (identity (array_element array i))
      done;
      !hash
    | Fields ->
      let size = Obj.size block in
      let scannable = Lean_share.scannable_fields block in
      let hash = ref (mix (Obj.tag block) size) in
      for i = 0 to scannable - 1 do
        hash := mix !hash (identity (Obj.field block i))
      done;
      hash_words !hash block ~first:scannable ~last:(size - 1)

let equal (a : Lean_value.t) (b : Lean_value.t) : bool =
  let a = Lean_value.to_obj a and b = Lean_value.to_obj b in
  a == b
  || Obj.is_block a && Obj.is_block b
     &&
     let shape_of_a = shape a in
     shape_of_a == shape b
     &&
     match shape_of_a with
     | Kept -> false
     | Leaf -> same_leaf a b
     | Bytes -> same_bytes (Obj.obj a) (Obj.obj b)
     | Floats -> same_floats (Obj.obj a) (Obj.obj b)
     | Elements ->
       let a : Lean_array.t = Obj.obj a and b : Lean_array.t = Obj.obj b in
       let size = Lean_array.size a in
       Lean_array.size b = size
       && same_elements size
            (fun i -> Lean_array.get a i == Lean_array.get b i)
            0
     | Fields ->
       let size = Obj.size a in
       let scannable = Lean_share.scannable_fields a in
       Obj.tag b = Obj.tag a
       && Obj.size b = size
       && Lean_share.scannable_fields b = scannable
       && same_elements scannable (fun i -> Obj.field a i == Obj.field b i) 0
       && same_words a b ~first:scannable ~last:(size - 1)

(** Lean's [ShareCommon.Internal.StateFactoryImpl]. Its two fields that are
    types are erased. Only Lean code creates a state. *)
type factory =
  { make_state : unit -> Obj.t * Obj.t; [@warning "-unused-field"]
    map_find : Obj.t -> Obj.t -> Obj.t option;
    map_insert : Obj.t -> Obj.t -> Obj.t -> Obj.t;
    set_find : Obj.t -> Obj.t -> Obj.t option;
    set_insert : Obj.t -> Obj.t -> Obj.t
  }

(** Lean's [ShareCommon.State]: the map and the set. *)
type state = Obj.t * Obj.t

let share_common_in_state factory ((map, set) : state) (value : Lean_value.t) :
    Lean_value.t * state =
  let value = Lean_value.to_obj value in
  let map = ref map in
  let set = ref set in
  let pending = ref [] in
  (* The representative of a subterm, if it is known. *)
  let known subterm =
    if Obj.is_int subterm
    then Some subterm
    else
      match shape subterm with
      | Kept -> Some subterm
      | Leaf | Bytes | Floats | Elements | Fields ->
        factory.map_find !map subterm
  in
  (* Records the representative of [source]. [candidate] is equal to [source],
     and its subterms are representatives. *)
  let record source candidate =
    let representative =
      match factory.set_find !set candidate with
      | Some found -> found
      | None ->
        set := factory.set_insert !set candidate;
        if candidate != source
        then map := factory.map_insert !map candidate candidate;
        candidate
    in
    map := factory.map_insert !map source representative
  in
  (* The representatives of the [count] subterms of a block, if all of them are
     known. Otherwise, the subterms whose representatives are not known are
     added to [pending]. *)
  let subterms count subterm =
    let known_subterms = Array.make count (Obj.repr 0) in
    let ready = ref true in
    for i = 0 to count - 1 do
      let value = subterm i in
      match known value with
      | Some representative -> known_subterms.(i) <- representative
      | None ->
        pending := value :: !pending;
        ready := false
    done;
    if !ready then Some known_subterms else None
  in
  (* Records the representative of [source] if the representatives of all its
     subterms are known, and returns whether it did. *)
  let visit source =
    match shape source with
    | Kept | Leaf | Bytes | Floats ->
      record source source;
      true
    | Elements -> (
      let array : Lean_array.t = Obj.obj source in
      let size = Lean_array.size array in
      match subterms size (array_element array) with
      | None -> false
      | Some shared ->
        let unchanged i = shared.(i) == array_element array i in
        record source
          (if same_elements size unchanged 0
           then source
           else make_array size shared);
        true)
    | Fields -> (
      let scannable = Lean_share.scannable_fields source in
      match subterms scannable (Obj.field source) with
      | None -> false
      | Some shared ->
        let unchanged i = shared.(i) == Obj.field source i in
        record source
          (if same_elements scannable unchanged 0
           then source
           else
             let copy = Obj.dup source in
             Array.iteri (Obj.set_field copy) shared;
             copy);
        true)
  in
  let rec visit_pending () =
    match !pending with
    | [] -> ()
    | source :: rest ->
      (* A block may have been added several times. *)
      if Option.is_some (known source) || visit source then pending := rest;
      visit_pending ()
  in
  if Option.is_none (known value)
  then (
    pending := [value];
    visit_pending ());
  ( Lean_value.unsafe_from_obj (Option.value (known value) ~default:value),
    (!map, !set) )
