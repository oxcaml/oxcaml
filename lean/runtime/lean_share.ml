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

    Lean code is not checked by OxCaml's type checker, so there is no static
    record of which values are safe to pass to another domain. As in Lean's
    runtime, this is decided at run time instead. A value can become reachable
    from another domain through the closure of a task, as the result of a task,
    as the value of a promise, or by being written to a shared reference or
    computed by a shared thunk. Before that happens, everything reachable from
    the value is visited, and every mutable object of the runtime found in this
    way is marked as shared (see [Lean_mark]). A marked object synchronises its
    own accesses. For example, a shared reference is read and written
    atomically, and shares every value written to it. Lean calls this operation
    [lean_mark_mt].

    An array is immutable (see [lean_vector.ml]), so it needs no synchronisation
    itself, though its elements may. It is marked like the other objects so that
    the visit stops at an array that is already shared. Its elements were
    visited when it was marked, and they have not changed since. Values
    reachable from those elements can change, but only inside shared objects,
    which share every value given to them. The mark belongs to the array, not to
    the blocks of which it is made, and two arrays may have blocks in common.
    The visit of one array therefore never stops because of the mark of another.
    An array that is still local is visited in full, even if some of the values
    that it reaches are already shared.

    The invariant is that an unmarked object is reachable from only one domain.
    It holds because a value only becomes reachable from another domain through
    a shared object or a task, and both of these first share the values given to
    them. The domain that shares a value is therefore the only one that can
    reach the unmarked objects that it finds. It may write their marks without
    any other domain observing the writes, since the other domains only see the
    objects after the value has been published through an atomic field or a
    queue.

    The constants of a module are reachable from every domain without any of
    these steps, so they must be shared when they are initialised (see
    [persist]). *)

type t : value mod portable contended = { value : Obj.t }
[@@unboxed] [@@unsafe_allow_any_mode_crossing]
(* The mode crossing relies on the following invariant. A [t] is created only by
   [share], in which case every mutable object reachable from the value is
   marked as shared and synchronises its own accesses, or by [local] (see its
   comment). *)

let[@inline] get t = t.value

(** Treats [value] as shared without visiting it. This is for a value stored in
    an object that is not itself marked as shared, such as the value of a task
    created by [Task.pure]. By the invariant, only the calling domain can reach
    such a value, and sharing the object later will share the value too. *)
let[@inline] local value = { value }

external address_bits : Obj.t -> int @@ portable = "%identity"

(** A hash of the address of [block], used to find it again in a table. The
    address is used for nothing else, and the tables compare entries with [==].
    If the collector moves a block, the block is therefore looked for in the
    wrong place and visited again, which is harmless. The result of
    [address_bits] is still the pointer, which is not a valid [int]. Setting its
    lowest bit makes it one. *)
let[@inline] address_hash block =
  ((Sys.opaque_identity (address_bits block) lor 1) * 0x9e37_79b9) lsr 4

(** The blocks already visited, once there are many of them. Marks stop the
    visit at the runtime's objects, but unmarked data can share subterms or, in
    the runtime's own values, contain cycles. *)
module Visited = struct
  type t =
    { mutable slots : Obj.t array;
      mutable count : int;
      mutable unrecorded : int
          (** The number of blocks that may still be visited without being
              recorded. Small values do not justify a table. *)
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

  (** Whether [block] is to be visited. While [unrecorded] is positive, the
      result is [true] and [block] is not recorded, so it may be visited again.
      After that, [block] is recorded, and the result is [true] only if it had
      not been recorded before. *)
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

(** Blocks that contain no values, such as strings and boxed numbers, are
    discarded here. *)
let[@inline] later visit value =
  if Obj.is_block value && Obj.tag value < Obj.no_scan_tag
  then visit.todo <- value :: visit.todo

let fields visit block ~first ~last =
  for i = first to last do
    later visit (Obj.field block i)
  done

(** The index of the first field of the environment of a closure. The fields
    before it contain code pointers and unboxed values, and must not be
    visited. *)
let start_of_environment closure =
  let info = Obj.raw_field closure 1 in
  Nativeint.to_int
    (Nativeint.shift_right_logical (Nativeint.shift_left info 9) 10)

(** The closure block that contains [infix], a pointer into the middle of a set
    of closures. *)
let enclosing_closure infix =
  Obj.add_offset infix (Int32.of_int (-(Obj.size infix * (Sys.word_size / 8))))

(** The length of the scannable prefix of [block], a constructor block. *)
let scannable_fields block =
  match Obj.Uniform_or_mixed.(repr (of_block block)) with
  | Uniform -> Obj.size block
  | Mixed { scannable_prefix_len } -> scannable_prefix_len

(** Marks [block] as shared. The first field of [block] must be [mark], the mark
    of an unshared object. *)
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
      (* Scalar arrays contain no values. *)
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

(** Marks as shared every mutable object of the runtime that is reachable from
    [value]. The calling domain must be entitled to use [value]. Immediates, and
    blocks that contain no values (strings, boxed numbers, channels), need no
    work. Only the test for a block is worth inlining at each call site, because
    this function is called wherever a constant of a module is initialised and
    on each write to a reference. *)
let[@inline] (share_value @ portable) (value : Obj.t) =
  if Obj.is_block value then share_block value

let (share @ portable) value =
  share_value value;
  { value }

(** Lean's [lean_mark_persistent]. It is applied to the constants of a module,
    to the result of an [initialize] declaration
    ([Lean_io.oxcaml_mark_persistent]), and to the values passed to
    [Runtime.markPersistent] and [Runtime.markMultiThreaded]. *)
let (persist @ portable) (value : 'a) : 'a =
  share_value (Obj.repr value);
  value
