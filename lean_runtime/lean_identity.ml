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

(** Numbers that identify objects.

    Lean code takes the address of an object and expects it never to change: it
    uses addresses as keys of hash tables, for instance. Here the collector
    moves objects: a minor collection moves what survives it out of the minor
    heap, and a compaction of the major heap, which the runtime decides on by
    itself at the end of a major collection as well as when asked to, moves what
    is there. So the first time an object is asked for its identity it is given
    a number that is not an address, which a table remembers for as long as the
    object lives.

    The table finds objects by their addresses, which are good for a while:
    those of the major heap until the next compaction, those of the minor heap
    until the next minor collection. A compaction begins by emptying the minor
    heaps, so a block that is still in the minor heap shows that nothing has
    moved since it was allocated; the addresses are brought up to date
    ([settle]) once it is found to have left.

    The cost: the first request for an object allocates an entry and a weak
    pointer, and later ones look the address up in a hash table, under a lock;
    after a minor collection the next request moves the entries of the objects
    that left the minor heap, and after a compaction it files every entry again.
    Entries of dead objects are removed as the table grows. *)

external pointer_as_int : Obj.t -> int = "%identity"

(** A number made from the address of [x]. The result of [pointer_as_int] is
    still the pointer, which is not a valid [int]; setting its lowest bit makes
    it one. *)
let[@inline] address_bits x = Sys.opaque_identity (pointer_as_int x) lor 1

external is_old : Obj.t -> bool = "caml_obj_is_shared" [@@noalloc]

type entry =
  { weak : Obj.t Weak.t;
    id : int
  }

let[@inline] object_of entry = Weak.get entry.weak 0

let next_id = Atomic.make 1

let fresh_entry x =
  let weak = Weak.create 1 in
  Weak.set weak 0 (Some x);
  { weak; id = Atomic.fetch_and_add next_id 1 }

(* Everything below is only used with the lock held. *)

let lock = Mutex.create ()

(** The numbered objects that are not in a minor heap, by address. An entry
    whose object has died may share its address with a later object: entries are
    checked against the object, and replaced. *)
let old : (int, entry) Hashtbl.t = Hashtbl.create 64

(** The numbered objects of the minor heaps of all the domains, by address. A
    minor collection empties the minor heap of every domain at once, so one
    table does for all of them, and every domain gives an object the same
    number. *)
let young : (int, entry) Hashtbl.t = Hashtbl.create 64

let fresh_canary () = Obj.repr (Sys.opaque_identity (ref 0))

(** A block that was in the minor heap when the addresses in the two tables were
    last known to be right, and stays there until something moves. *)
let canary = ref (fresh_canary ())

let[@inline] collected () = is_old !canary

let compactions () = (Gc.quick_stat ()).compactions

(** How many compactions there had been when [old] was last filed. *)
let compactions_seen = ref (compactions ())

(** Enters [entry] in [old] under the address of its object, which must not be
    in a minor heap, if it is alive. *)
let file entry =
  match object_of entry with
  | Some x -> Hashtbl.replace old (address_bits x) entry
  | None -> ()

let sweep_at = ref 1024

let sweep () =
  if Hashtbl.length old > !sweep_at
  then (
    Hashtbl.filter_map_inplace
      (fun _ entry -> if Weak.check entry.weak 0 then Some entry else None)
      old;
    sweep_at := (2 * Hashtbl.length old) + 1024)

(** After a minor collection: the objects in [young] that are alive are in the
    major heap now, and those in [old] have moved if there was a compaction.
    Should a compaction happen meanwhile, this starts again. *)
let rec settle () =
  let count = compactions () in
  if count <> !compactions_seen
  then (
    let entries = Hashtbl.fold (fun _ entry acc -> entry :: acc) old [] in
    Hashtbl.clear old;
    List.iter file entries;
    compactions_seen := count);
  Hashtbl.iter (fun _ entry -> file entry) young;
  Hashtbl.reset young;
  sweep ();
  let fresh = fresh_canary () in
  if compactions () <> count then settle () else canary := fresh

(** The number of [x], entered in [table] under its address, or [None] if a
    collection got in the way. An entry found under the address of [x] whose
    object is [x] is that of [x] whatever happened; a new one is only entered
    under an address read with no collection since the last [settle]: if there
    was one, [x] may have moved, with its number in [young] or filed under
    another address. *)
let find_or_add table x =
  let found =
    match Hashtbl.find_opt table (address_bits x) with
    | None -> None
    | Some entry -> (
      match object_of entry with
      | Some found when found == x -> Some entry.id
      | Some _ | None -> None)
  in
  match found with
  | Some _ -> found
  | None ->
    let entry = fresh_entry x in
    let address = address_bits x in
    if collected ()
    then None
    else (
      Hashtbl.replace table address entry;
      Some entry.id)

let locked_id x =
  if collected () then settle ();
  find_or_add (if is_old x then old else young) x

(** A number that identifies the block [x] for as long as it lives, the same in
    every domain. *)
let rec id (x : Obj.t) : int =
  match Mutex.protect lock (fun () -> locked_id x) with
  | Some id -> id
  | None -> id x
