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
    uses addresses as keys of hash tables, for instance. Here the minor
    collector moves objects. An object that is no longer in the minor heap stays
    where it is (the major heap is only compacted on request), so its address
    identifies it, unless it was asked for its identity while it was still in
    the minor heap: such an object is given a number that is not an address,
    which a table remembers for as long as the object lives. *)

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

(* The numbers made from addresses are odd, and these are even. *)
let next_id = Atomic.make 1

let fresh_id () = Atomic.fetch_and_add next_id 1 * 2

(** The numbered objects that have left the minor heap, by address. An entry
    whose object has died may share its address with a later object: entries are
    checked against the object, and replaced. *)
let old : (int, entry) Hashtbl.t = Hashtbl.create 64

let old_lock = Mutex.create ()

let sweep_at = ref 1024

let sweep () =
  if Hashtbl.length old > !sweep_at
  then (
    Hashtbl.filter_map_inplace
      (fun _ entry -> if Weak.check entry.weak 0 then Some entry else None)
      old;
    sweep_at := (2 * Hashtbl.length old) + 1024)

(** The number of [x], which is not in the minor heap. To be called with the
    lock held. *)
let old_id x =
  let address = address_bits x in
  match Hashtbl.find_opt old address with
  | None -> address
  | Some entry -> (
    match object_of entry with
    | Some found when found == x -> entry.id
    | Some _ | None -> address)

(* The numbered objects of the minor heaps of all the domains, by address. A
   minor collection empties the minor heap of every domain at once, so one table
   does for all of them, and every domain gives an object the same number: the
   addresses are good until the next minor collection, which [canary] reveals by
   leaving the minor heap itself. Both are only used with the lock held. *)

let young : (int, entry) Hashtbl.t = Hashtbl.create 64

let fresh_canary () = Obj.repr (Sys.opaque_identity (ref 0))

let canary = ref (fresh_canary ())

let[@inline] collected () = is_old !canary

(** After a minor collection: the objects in [young] that are alive are in the
    major heap now. *)
let migrate () =
  Hashtbl.iter
    (fun _ entry ->
      match object_of entry with
      | Some x -> Hashtbl.replace old (address_bits x) entry
      | None -> ())
    young;
  sweep ();
  Hashtbl.reset young;
  canary := fresh_canary ()

(** The number of [x], which was in the minor heap a moment ago, or [None] if a
    minor collection got in the way. An entry found under an address that [x]
    had since the last [migrate] is that of [x], wherever [x] is now. *)
let young_id x =
  match Hashtbl.find_opt young (address_bits x) with
  | Some entry -> Some entry.id
  | None ->
    let weak = Weak.create 1 in
    Weak.set weak 0 (Some x);
    let entry = { weak; id = fresh_id () } in
    (* [x] is only entered under an address read with no collection since the
       last [migrate]. *)
    let address = address_bits x in
    if collected ()
    then None
    else (
      Hashtbl.add young address entry;
      Some entry.id)

let locked_id x =
  if collected () then migrate ();
  if is_old x
  then
    let id = old_id x in
    (* A collection since [migrate] may have moved [x], with its number still in
       [young]. *)
    if collected () then None else Some id
  else young_id x

(** A number that identifies the block [x] for as long as it lives, the same in
    every domain. *)
let rec id (x : Obj.t) : int =
  match Mutex.protect old_lock (fun () -> locked_id x) with
  | Some id -> id
  | None -> id x
