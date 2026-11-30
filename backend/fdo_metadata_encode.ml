(******************************************************************************
 *                                  OxCaml                                    *
 *                               Jane Street                                  *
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

module D = Asm_targets.Asm_directives
module L = Asm_targets.Asm_label
module Hash = Fdo_counter.Position_hash
module Metadata_format = Fdo_metadata_format

module Event = struct
  type t =
    | Conditional_branch of
        { taken : Fdo_annotation.t;
          fallthrough : Fdo_annotation.t
        }
    | Call of
        { return_address : L.t;
          counter : Fdo_counter.t
        }
    | Tail_call of Fdo_counter.t
    | Indirect_jump of
        { target : L.t;
          taken : Fdo_annotation.t
        }
    | Exception_handler
end

type t =
  { record_names : bool;
    mutable functions : L.t Metadata_format.Function.t list;
        (** most recent first *)
    names : string Hash.Tbl.t;  (** empty without -fdo-metadata-names *)
    body_hashes : Fdo_counter.Body_hash.t Hash.Tbl.t;
        (** of every compiled instrumented function, executed or not, so a
            profile can tell an unexecuted function from one whose body changed
        *)
    mutable dropped :
      (Fdo_dropped_counters.Reason.t * Fdo_counter.Hashed.t) list
        (** empty without -fdo-metadata-dropped-counters *)
  }

type function_metadata =
  { unit_metadata : t;
    start : L.t;
    mutable rev_entries : L.t Metadata_format.Entry.t list
  }

let create ~record_names =
  { record_names;
    functions = [];
    names = Hash.Tbl.create 64;
    body_hashes = Hash.Tbl.create 64;
    dropped = []
  }

(* CR-someday yusumez: hashes are 32 bits, so collisions are possible. They are
   rare enough that both tables just keep the first binding. We should check
   whether we care. *)
let add_first table hash value =
  if not (Hash.Tbl.mem table hash) then Hash.Tbl.add table hash value

let hash_counter t counter =
  if t.record_names
  then
    List.iter
      (fun position ->
        add_first t.names
          (Fdo_counter.Position.hash position)
          (Fdo_counter.Position.to_string position))
      (Fdo_counter.position counter :: Fdo_counter.inlining_stack counter);
  Fdo_counter.hash counter

let hash_annotation t annotation =
  List.map (hash_counter t) (Fdo_annotation.to_list annotation)

let add_entry fn address action =
  fn.rev_entries
    <- ({ address; action } : _ Metadata_format.Entry.t) :: fn.rev_entries

let add_counters fn address
    (action : Fdo_counter.Hashed.t -> L.t Metadata_format.Action.t) counters =
  (* Outermost hashes first, so that consecutive counters share their outer
     hashes (see [Metadata_format.Counter_sharing]). *)
  List.map List.rev counters
  |> List.sort_uniq (List.compare Hash.compare)
  |> List.map List.rev
  |> List.iter (fun counter -> add_entry fn address (action counter))

let record_body t ~function_ ~body_hash =
  add_first t.body_hashes
    (Fdo_counter.Function.entry_position_hash function_)
    body_hash

let begin_function t ~start ~entry_annotation =
  let fn = { unit_metadata = t; start; rev_entries = [] } in
  add_counters fn start
    (fun counter -> Count_executed counter)
    (hash_annotation t entry_annotation);
  fn

let record_event fn address (event : Event.t) =
  let t = fn.unit_metadata in
  match event with
  | Conditional_branch { taken; fallthrough } ->
    add_counters fn address
      (fun counter -> Count_taken counter)
      (hash_annotation t taken);
    add_counters fn address
      (fun counter -> Count_fallthrough counter)
      (hash_annotation t fallthrough)
  | Call { return_address; counter } ->
    add_entry fn address
      (Count_call { return_address; counter = hash_counter t counter })
  | Tail_call counter ->
    add_entry fn address (Count_tail_call (hash_counter t counter))
  | Indirect_jump { target; taken } ->
    add_counters fn address
      (fun counter -> Count_indirect_jump { target; counter })
      (hash_annotation t taken)
  | Exception_handler -> add_entry fn address Unwind_to_handler

let end_function fn ~finish =
  let t = fn.unit_metadata in
  if not (List.is_empty fn.rev_entries)
  then
    t.functions
      <- ({ start = fn.start; finish; entries = List.rev fn.rev_entries }
           : _ Metadata_format.Function.t)
         :: t.functions

let set_dropped t dropped =
  t.dropped
    <- List.map
         (fun (counter, reason) -> reason, hash_counter t counter)
         (Fdo_dropped_counters.to_list dropped)

(* CR-someday yusumez: This section directive is ELF syntax, so the metadata
   does not assemble on macOS, which would need a Mach-O section. *)
let section =
  Asm_targets.Asm_section.Custom
    { names = [Metadata_format.section_name];
      flags = Some "";
      args = ["@progbits"];
      is_delayed = false
    }

(* Bytes are buffered, and flushed as a string directive before any other
   directive. *)
module Writer = struct
  type t = Buffer.t

  let create () = Buffer.create 4096

  let flush t =
    if Buffer.length t > 0
    then (
      D.string (Buffer.contents t);
      Buffer.clear t)

  let byte t n = Buffer.add_char t (Char.chr n)

  (* Unsigned Little Endian Base 128. Split into 7-bit chunks and fill the 8th
     bit with whether there are more bytes ahead. *)
  let rec uleb t n =
    if n < 0x80
    then byte t n
    else (
      byte t (n land 0x7f lor 0x80);
      uleb t (n lsr 7))

  let int32 t n = Buffer.add_int32_le t n

  let hash t hash = int32 t (Hash.to_int32 hash)

  let hashes t hashes =
    uleb t (List.length hashes);
    List.iter (hash t) hashes

  let raw_string t s = Buffer.add_string t s

  let directive t emit =
    flush t;
    emit ()

  let label t label = directive t (fun () -> D.label label)

  let delta t ~upper ~lower =
    directive t (fun () -> D.delta_uleb128 ~upper ~lower)
end

(* The encoding of a counter after [previous], and whether it is shared: shared
   if that is shorter than in full. *)
let encode_counter ~previous counter =
  let ({ drop; push } : Metadata_format.Counter_sharing.t) =
    Metadata_format.Counter_sharing.diff ~previous counter
  in
  let shared w =
    Writer.uleb w drop;
    Writer.hashes w push
  in
  let full w = Writer.hashes w counter in
  let size encode =
    let w = Writer.create () in
    encode w;
    Buffer.length w
  in
  if size shared < size full then true, shared else false, full

(* Returns the counter the next entry is encoded relative to. All labels of a
   function live in one text section, so offsets are assembler constants. *)
let encode_entry w ~start ~previous
    ({ address; action } : L.t Metadata_format.Entry.t) =
  Writer.delta w ~upper:address ~lower:start;
  let shared, write_counter =
    match Metadata_format.Action.counter action with
    | Some counter -> encode_counter ~previous counter
    | None -> false, ignore
  in
  Writer.byte w (Metadata_format.Action.to_flags action ~shared);
  (match action with
  | Count_call { return_address; _ } ->
    Writer.delta w ~upper:return_address ~lower:address
  | Count_indirect_jump { target; _ } ->
    Writer.delta w ~upper:target ~lower:start
  | Count_taken _ | Count_fallthrough _ | Count_executed _ | Count_tail_call _
  | Unwind_to_handler ->
    ());
  write_counter w;
  Metadata_format.Counter_sharing.next ~previous action

let encode_function w
    ({ start; finish; entries } : L.t Metadata_format.Function.t) =
  Writer.label w start;
  Writer.delta w ~upper:finish ~lower:start;
  Writer.uleb w (List.length entries);
  let (_ : Fdo_counter.Hashed.t) =
    List.fold_left
      (fun previous entry -> encode_entry w ~start ~previous entry)
      Metadata_format.Counter_sharing.initial entries
  in
  ()

let sorted_bindings table =
  Hash.Tbl.fold (fun key value acc -> (key, value) :: acc) table []
  |> List.sort (fun (a, _) (b, _) -> Hash.compare a b)

let encode_tables w (t : L.t Metadata_format.t) =
  Writer.uleb w (Hash.Tbl.length t.body_hashes);
  List.iter
    (fun (hash, body_hash) ->
      Writer.hash w hash;
      Writer.int32 w (Fdo_counter.Body_hash.to_int32 body_hash))
    (sorted_bindings t.body_hashes);
  Writer.uleb w (Hash.Tbl.length t.names);
  List.iter
    (fun (hash, name) ->
      Writer.hash w hash;
      Writer.directive w (fun () ->
          D.offset_into_dwarf_section_label ~width:Thirty_two Debug_str
            (D.cache_string (DWARF Debug_str) name)))
    (sorted_bindings t.names);
  Writer.uleb w (List.length t.dropped);
  List.iter
    (fun (reason, counter) ->
      Writer.byte w (Fdo_dropped_counters.Reason.to_int reason);
      Writer.hashes w counter)
    t.dropped

let emit_section t =
  let metadata : L.t Metadata_format.t =
    { functions = List.rev t.functions;
      body_hashes = t.body_hashes;
      names = t.names;
      dropped = t.dropped
    }
  in
  if
    not
      (List.is_empty metadata.functions
      && Hash.Tbl.length metadata.body_hashes = 0
      && List.is_empty metadata.dropped)
  then (
    let w = Writer.create () in
    let after_length = L.create section in
    let fragment_end = L.create section in
    D.switch_to_section section;
    Writer.raw_string w Metadata_format.magic;
    Writer.directive w (fun () ->
        D.between_labels_64_bit ~upper:fragment_end ~lower:after_length ();
        D.define_label after_length);
    Writer.uleb w Metadata_format.version;
    Writer.uleb w (List.length metadata.functions);
    List.iter (encode_function w) metadata.functions;
    encode_tables w metadata;
    Writer.directive w (fun () -> D.define_label fragment_end);
    (* Emits the names, and forgets them: with -g, DWARF emission emits its own
       strings later. *)
    D.emit_cached_strings ())
