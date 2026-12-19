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

(** Lean values that several domains may use.

    Lean code is not checked by OxCaml's type checker, so nothing there says
    which values are safe to hand to another domain. As in Lean's runtime, it is
    decided at run time instead: before a value is made reachable from another
    domain (in the closure of a task, the result of one, the value of a promise,
    or anything written to a reference or computed by a thunk that is itself
    shared) everything reachable from it is visited and every mutable object of
    the runtime is marked as shared (see [Lean_mark]). An object so marked
    protects itself: a shared reference is read and written atomically and
    shares what is written to it, and so on. Lean calls this [lean_mark_mt].

    An array is immutable (see [lean_vector.ml]), so it has nothing to protect,
    but what it holds may have. It is marked like the others so that the visit
    stops at an array that is shared already: its elements were visited when it
    was marked, and it has the same ones ever since. What they hold in turn can
    change, but only in an object that is shared, which shares what it is
    given. Only the array has a mark, not the blocks that it is made of, which
    two arrays may have in common. So the visit of one array never stops
    because of the mark of another: an array that is still local is visited in
    full when its turn comes, though some of what it reaches is shared already.

    The invariant is that an object that is not marked can be reached from one
    domain only. It holds because a value only ever becomes reachable from
    another domain through a shared object, or through a task, and all of those
    share what they are given first. So the domain that shares a value is the
    only one that can reach the unmarked objects it finds, and it may write
    their marks without any other domain seeing it happen; the other domains see
    the objects only after the value is published through an atomic field or a
    queue.

    The constants of a module are reachable from every domain without going
    through any of this, so they must be shared when they are initialised
    ([persist]). *)

type t : value mod portable contended = { value : Obj.t }
[@@unboxed] [@@unsafe_allow_any_mode_crossing]
(* The invariant behind the mode crossing: a [t] is made only by [share], so
   every mutable object reachable from the value is marked as shared and
   synchronises its own accesses, or by [local] (see there). *)

let[@inline] get t = t.value

(** [value] seen as shared, without visiting it. This is for a value held by an
    object that is not itself marked as shared, such as the value of a task made
    by [Task.pure]: by the invariant only the calling domain can reach it, and
    sharing the object later shares the value. *)
let[@inline] local value = { value }

external address_bits : Obj.t -> int @@ portable = "%identity"

(** A number for finding [block] again in a table. Nothing else is done with the
    address, and the tables compare what they find with [==], so that a block
    which the collector has moved is only looked for in the wrong place: it is
    then visited again, which is harmless. The result of [address_bits] is
    still the pointer, which is not a valid [int]; setting its lowest bit
    makes it one. *)
let[@inline] address_hash block =
  ((Sys.opaque_identity (address_bits block) lor 1) * 0x9e37_79b9) lsr 4

(** The blocks already visited, once there are many of them: marks stop the
    visit at the runtime's objects, but data without marks can share subterms,
    or (in the runtime's own values) have cycles. *)
module Visited = struct
  type t =
    { mutable slots : Obj.t array;
      mutable count : int;
      mutable unrecorded : int
          (** How many blocks may still be visited without being recorded: small
              values are not worth a table. *)
    }

  let[@inline] empty () = Obj.repr 0

  let create () = { slots = [||]; count = 0; unrecorded = 256 }

  let rec insert slots block index =
    let index = index land (Array.length slots - 1) in
    let found = Array.unsafe_get slots index in
    if found == block
    then false
    else if found == empty ()
    then (
      Array.unsafe_set slots index block;
      true)
    else insert slots block (index + 1)

  let grow t =
    let slots = Array.make (max 1024 (2 * Array.length t.slots)) (empty ()) in
    Array.iter
      (fun block ->
        if block != empty ()
        then ignore (insert slots block (address_hash block) : bool))
      t.slots;
    t.slots <- slots

  (** Whether [block] has not been visited before; it has been now. *)
  let add t block =
    if t.unrecorded > 0
    then (
      t.unrecorded <- t.unrecorded - 1;
      true)
    else (
      if 2 * t.count >= Array.length t.slots then grow t;
      let fresh = insert t.slots block (address_hash block) in
      if fresh then t.count <- t.count + 1;
      fresh)
end

type visit =
  { visited : Visited.t;
    mutable todo : Obj.t list
  }

(** Blocks that hold no values (strings, boxed numbers) are dropped here. *)
let[@inline] later visit value =
  if Obj.is_block value && Obj.tag value < Obj.no_scan_tag
  then visit.todo <- value :: visit.todo

let fields visit block ~first ~last =
  for i = first to last do
    later visit (Obj.field block i)
  done

(** The first field of the environment of a closure: the fields before it hold
    code pointers and unboxed values, and are not to be visited. *)
let start_of_environment closure =
  let info = Obj.raw_field closure 1 in
  Nativeint.to_int
    (Nativeint.shift_right_logical (Nativeint.shift_left info 9) 10)

(** The closure that [infix], a pointer into the middle of a set of closures, is
    part of. *)
let enclosing_closure infix =
  Obj.add_offset infix (Int32.of_int (-(Obj.size infix * (Sys.word_size / 8))))

(** The length of the scanned prefix of [block], a constructor block. *)
let scannable_fields block =
  match Obj.Uniform_or_mixed.(repr (of_block block)) with
  | Uniform -> Obj.size block
  | Mixed { scannable_prefix_len } -> scannable_prefix_len

(** Marks [block], whose first field is the mark [mark] of an object that is not
    shared, as shared. *)
let mark_shared block (mark : Lean_mark.t) =
  match Lean_mark.kind mark with
  | Array | Byte_array | Float_array -> Lean_vector.share (Obj.obj block)
  | Ref | Thunk | Task ->
    Obj.set_field block 0 (Obj.repr (Lean_mark.shared mark))
  | Nothing -> ()

let plain_block visit block =
  if Visited.add visit.visited block
  then fields visit block ~first:0 ~last:(scannable_fields block - 1)

let tagged_zero visit block =
  let scannable = scannable_fields block in
  if scannable = 0 || scannable > 8
  then plain_block visit block
  else
    let mark = Lean_mark.find (Obj.field block 0) in
    match Lean_mark.kind mark, Lean_mark.is_shared mark with
    | Nothing, _ -> plain_block visit block
    | (Array | Byte_array | Float_array | Ref | Thunk | Task), true -> ()
    | (Byte_array | Float_array), false ->
      (* They hold no values. *)
      mark_shared block mark
    | Array, false ->
      mark_shared block mark;
      Lean_array.iter_leaves (Obj.obj block) (fun leaf ->
          fields visit leaf ~first:0 ~last:(Obj.size leaf - 1))
    | (Ref | Thunk | Task), false ->
      mark_shared block mark;
      fields visit block ~first:1 ~last:(scannable - 1)

let visit_block visit block =
  let tag = Obj.tag block in
  if tag = 0
  then tagged_zero visit block
  else if tag >= Obj.no_scan_tag || tag = Obj.cont_tag
  then ()
  else if tag = Obj.closure_tag
  then (
    if Visited.add visit.visited block
    then
      fields visit block
        ~first:(start_of_environment block)
        ~last:(Obj.size block - 1))
  else if tag = Obj.infix_tag
  then later visit (enclosing_closure block)
  else plain_block visit block

let rec drain visit =
  match visit.todo with
  | [] -> ()
  | block :: todo ->
    visit.todo <- todo;
    visit_block visit block;
    drain visit

let[@inline never] (share_block @ portable) (block : Obj.t) =
  if Obj.tag block < Obj.no_scan_tag
  then
    let visit = { visited = Visited.create (); todo = [block] } in
    drain visit

(** Marks every mutable object of the runtime reachable from [value], which the
    calling domain must be entitled to use, as shared. Blocks that hold no
    values (strings, boxed numbers, channels) and immediate values need nothing.
    Only the test for a block is worth having at each use: this is called
    where every constant of a module is initialised, and on each write to a
    reference. *)
let[@inline] (share_value @ portable) (value : Obj.t) =
  if Obj.is_block value then share_block value

let (share @ portable) value =
  share_value value;
  { value }

(** Lean's [lean_mark_persistent]: for a constant of a module, the result of an
    [initialize] declaration ([Lean_io.oxcaml_mark_persistent]), and the value
    of [Runtime.markPersistent] and [Runtime.markMultiThreaded]. *)
let (persist @ portable) (value : 'a) : 'a =
  share_value (Obj.repr value);
  value
