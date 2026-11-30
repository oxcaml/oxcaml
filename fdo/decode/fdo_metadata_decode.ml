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

module Hash = Fdo_counter.Position_hash
module Metadata_format = Fdo_metadata_format

exception Malformed of string

let fail fmt = Printf.ksprintf (fun message -> raise (Malformed message)) fmt

type t = int64 Metadata_format.t

(* Reads a fragment of the section, up to [limit]. *)
module Reader = struct
  type t =
    { data : string;
      mutable pos : int;
      limit : int
    }

  let create data ~pos ~limit = { data; pos; limit }

  let at_end t = t.pos >= t.limit

  let need t n = if n < 0 || n > t.limit - t.pos then fail "truncated section"

  let string t n =
    need t n;
    let s = String.sub t.data t.pos n in
    t.pos <- t.pos + n;
    s

  let byte t =
    need t 1;
    let b = Char.code t.data.[t.pos] in
    t.pos <- t.pos + 1;
    b

  let u32 t =
    need t 4;
    let n = String.get_int32_le t.data t.pos in
    t.pos <- t.pos + 4;
    n

  let u64 t =
    need t 8;
    let n = String.get_int64_le t.data t.pos in
    t.pos <- t.pos + 8;
    n

  (* Unsigned Little Endian Base 128, see [Fdo_metadata_encode]. *)
  let uleb t =
    let rec go ~shift acc =
      let b = byte t in
      if shift > 56 then fail "ULEB128 integer too large";
      let acc = acc lor ((b land 0x7f) lsl shift) in
      if b land 0x80 = 0 then acc else go ~shift:(shift + 7) acc
    in
    go ~shift:0 0

  let hash t = Hash.of_int32 (u32 t)

  (* [f] applied [n] times in order, for a count [n] read first. The elements
     take at least a byte each, which bounds [n]. *)
  let list t ~f =
    let n = uleb t in
    need t n;
    Seq.fold_left (fun acc _ -> f t :: acc) [] (Seq.init n Fun.id) |> List.rev

  (* [f]'s results threaded through [n] elements, for a count [n] read first. *)
  let fold t ~init ~f =
    let n = uleb t in
    need t n;
    Seq.fold_left (fun acc _ -> f t acc) init (Seq.init n Fun.id)
end

let read_hashes r = Reader.list r ~f:Reader.hash

(* The counter of an entry, in full or relative to [previous]. *)
let read_counter r ~previous ~shared =
  let counter =
    if not shared
    then read_hashes r
    else
      let drop = Reader.uleb r in
      let push = read_hashes r in
      match Metadata_format.Counter_sharing.apply ~previous { drop; push } with
      | Some counter -> counter
      | None ->
        fail "shared counter drops more hashes than the previous one has"
  in
  if List.is_empty counter then fail "empty counter";
  counter

let address_in ~start ~finish offset =
  let address = Int64.add start (Int64.of_int offset) in
  if Int64.compare address finish >= 0 then fail "address outside function";
  address

let read_entry r ~start ~finish ~previous : _ Metadata_format.Entry.t =
  let address = address_in ~start ~finish (Reader.uleb r) in
  let return_address () =
    let length = Reader.uleb r in
    if length = 0 then fail "empty call instruction";
    let return_address = Int64.add address (Int64.of_int length) in
    if Int64.compare return_address finish > 0
    then fail "call instruction outside function";
    return_address
  in
  let target () = address_in ~start ~finish (Reader.uleb r) in
  let flags = Reader.byte r in
  match
    Metadata_format.Action.of_flags flags ~return_address ~target
      ~counter:(read_counter r ~previous)
  with
  | Some action -> { address; action }
  | None -> fail "invalid flags"

let read_function r : _ Metadata_format.Function.t =
  let start = Reader.u64 r in
  let length = Reader.uleb r in
  if length = 0 then fail "empty function";
  let finish = Int64.add start (Int64.of_int length) in
  if Int64.unsigned_compare finish start <= 0
  then fail "function range overflow";
  let _, rev_entries =
    Reader.fold r ~init:(Metadata_format.Counter_sharing.initial, [])
      ~f:(fun r (previous, rev_entries) ->
        let entry = read_entry r ~start ~finish ~previous in
        ( Metadata_format.Counter_sharing.next ~previous entry.action,
          entry :: rev_entries ))
  in
  { start; finish; entries = List.rev rev_entries }

(* CR-someday yusumez: hashes are 32 bits, so collisions are possible. As in
   [Fdo_metadata_encode], the tables keep the first binding. *)
let add_first table hash value =
  if not (Hash.Tbl.mem table hash) then Hash.Tbl.add table hash value

(* The NUL-terminated string at [offset] in [debug_str]. *)
let debug_string ~debug_str offset =
  match debug_str with
  | None -> fail "names without a .debug_str section"
  | Some debug_str -> (
    if offset < 0 || offset >= String.length debug_str
    then fail "name outside .debug_str";
    match String.index_from_opt debug_str offset '\000' with
    | None -> fail "unterminated name in .debug_str"
    | Some finish -> String.sub debug_str offset (finish - offset))

(* The fragment at [pos], one per compilation unit, and the position of the next
   one. *)
let read_fragment metadata ~debug_str ~body_hashes ~names pos =
  let header = Reader.create metadata ~pos ~limit:(String.length metadata) in
  if not (String.equal (Reader.string header 4) Metadata_format.magic)
  then fail "bad magic";
  let length = Reader.u64 header in
  if
    Int64.compare length 0L < 0
    || Int64.compare length (Int64.of_int (header.limit - header.pos)) > 0
  then fail "truncated fragment";
  let limit = header.pos + Int64.to_int length in
  let r = Reader.create metadata ~pos:header.pos ~limit in
  let version = Reader.uleb r in
  if version <> Metadata_format.version
  then fail "unsupported version %d" version;
  let functions = Reader.list r ~f:read_function in
  Reader.fold r ~init:() ~f:(fun r () ->
      let hash = Reader.hash r in
      add_first body_hashes hash (Fdo_counter.Body_hash.of_int32 (Reader.u32 r)));
  Reader.fold r ~init:() ~f:(fun r () ->
      let hash = Reader.hash r in
      let offset = Int32.to_int (Reader.u32 r) land 0xffff_ffff in
      add_first names hash (debug_string ~debug_str offset));
  let dropped =
    Reader.list r ~f:(fun r ->
        let reason =
          match Fdo_dropped_counters.Reason.of_int (Reader.byte r) with
          | Some reason -> reason
          | None -> fail "invalid reason of a dropped counter"
        in
        reason, read_hashes r)
  in
  if not (Reader.at_end r) then fail "trailing bytes in a fragment";
  (functions, dropped), limit

let parse ~metadata ~debug_str : t =
  let body_hashes = Hash.Tbl.create 256 and names = Hash.Tbl.create 256 in
  let fragments =
    Seq.unfold
      (fun pos ->
        if pos >= String.length metadata
        then None
        else Some (read_fragment metadata ~debug_str ~body_hashes ~names pos))
      0
    |> List.of_seq
  in
  { functions = List.concat_map fst fragments;
    body_hashes;
    names;
    dropped = List.concat_map snd fragments
  }

let name (t : t) hash =
  match Hash.Tbl.find_opt t.names hash with
  | Some name -> name
  | None -> Hash.to_string hash

let counter_to_string t counter =
  String.concat " <- " (List.map (name t) counter)

let function_name t fn =
  Option.fold ~none:"?" ~some:(name t) (Metadata_format.Function.entry fn)

let print_action t ppf (action : int64 Metadata_format.Action.t) =
  let counter keyword what counter =
    Format.fprintf ppf "%s %s(%s)" what keyword (counter_to_string t counter)
  in
  match action with
  | Count_taken c -> counter Fdo_annotation.Keyword.edge "taken" c
  | Count_fallthrough c -> counter Fdo_annotation.Keyword.edge "fallthrough" c
  | Count_executed c -> counter Fdo_annotation.Keyword.edge "executed" c
  | Count_indirect_jump { counter = c; _ } ->
    counter Fdo_annotation.Keyword.edge "indirect_jump" c
  | Count_call { counter = c; _ } ->
    counter Fdo_annotation.Keyword.callsite "call" c
  | Count_tail_call c -> counter Fdo_annotation.Keyword.callsite "tail_call" c
  | Unwind_to_handler -> Format.pp_print_string ppf "unwind_to_handler"

let print ppf (t : t) =
  List.iter
    (fun (fn : _ Metadata_format.Function.t) ->
      Format.fprintf ppf "function %s@." (function_name t fn);
      List.iter
        (fun ({ action; _ } : _ Metadata_format.Entry.t) ->
          Format.fprintf ppf "  %a@." (print_action t) action)
        fn.entries)
    t.functions;
  Format.fprintf ppf "bodies:@.";
  Hash.Tbl.fold
    (fun hash body_hash acc -> (name t hash, body_hash) :: acc)
    t.body_hashes []
  |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  |> List.iter (fun (name, body_hash) ->
      Format.fprintf ppf "  %s %a@." name Fdo_counter.Body_hash.print body_hash);
  Format.fprintf ppf "dropped:@.";
  List.iter
    (fun (reason, counter) ->
      Format.fprintf ppf "  %s: %s@."
        (Fdo_dropped_counters.Reason.to_string reason)
        (counter_to_string t counter))
    t.dropped
