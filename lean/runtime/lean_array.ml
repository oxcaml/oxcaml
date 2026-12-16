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

(** Lean arrays.

    Lean updates an array in place when its reference count says that nothing
    else refers to it, and copies it otherwise. There are no reference counts
    here. Instead an update always happens in place, in a buffer that the
    versions of an array have in common, and what it overwrote is recorded in a
    log that they have in common too. An array is a position in such a log: the
    array made last is at its end and reads the buffer as it is, and an earlier
    one that is used again is given a buffer of its own, a copy in which what
    the log recorded since has been put back. An array that is used linearly is
    therefore never copied, and one that is not is copied about as often as Lean
    would copy it.

    Nothing refers from an array to the arrays made from it, so those that are
    no longer used are collected like any other short-lived value. The price is
    that the log keeps alive the elements that were replaced, whether or not an
    earlier array remains that could ask for them. So a log is given up for a
    new one, with a copy of the buffer, once it has as many entries as the array
    has elements, and 16 more: an array keeps alive at most that many elements
    besides its own.

    An array that several domains can reach is marked as shared by [Lean_share],
    which is what makes it safe to use from them: from then on nothing can
    update its buffer or its log in place, so nothing of it is written after it
    is marked. An array that is not marked belongs to one domain. *)

type log =
  { buffer : Obj.t;
        (** The elements, in a block that may be longer than the arrays. The
            fields from [size] on hold immediate values. *)
    mutable size : int;
        (** The size of the array that may update the buffer, or -1 if none may.
            With [length] unchanged it only grows. *)
    mutable length : int;  (** How many updates have been recorded. *)
    mutable entries : Obj.t
        (** For the update numbered [n], the index it wrote at in field [2 * n]
            and the element that was there in the next. Each field is written
            once, having held 0 until then. *)
  }

type t =
  { mutable mark : Lean_mark.t;
        (** The first field, where [Lean_share] looks for it. *)
    mutable log : log;
    mutable position : int;
        (** The length that the log had when the array was made. While it has
            that length the buffer holds the elements of the array, and the
            array may update it if the log has its size as well. *)
    size : int
  }

(* These are functions so that what uses them is portable: a value of type
   [Obj.t] defined here would not be. *)
let[@inline] no_elements () = Obj.repr [||]

let[@inline] unused () = Obj.repr 0

(* The blocks of elements are seen as arrays of a type that is declared not to
   be [float], so that reading and writing a field does not first ask whether
   the block is an array of unboxed floats, as [Obj.field] does. They never are:
   the blocks are made here, with tag 0, and an element that is a float is
   boxed. *)
type slot : value mod non_float

let[@inline] slot (value : Obj.t) : slot = Obj.magic value

let[@inline] value (slot : slot) : Obj.t = Obj.magic slot

let[@inline] slots (block : Obj.t) : slot array = Obj.obj block

let[@inline] field block index = value (Array.unsafe_get (slots block) index)

(** Stores with the write barrier. *)
let[@inline] set_field block index value =
  Array.unsafe_set (slots block) index (slot value)

(** Stores without the write barrier, which is sound only when the field holds
    an immediate value and is given one: the barrier does nothing then, as it
    only acts on an old value that is a block (which it may have to mark) and on
    a new one that is a young block (which it has to remember). *)
let[@inline] set_immediate (block : Obj.t) index (value : Obj.t) =
  Array.unsafe_set (Obj.obj block : int array) index (Obj.obj value : int)

(** Stores [value] in a field that holds [old]. *)
let[@inline] store block index ~old value =
  if Obj.is_int old && Obj.is_int value
  then set_immediate block index value
  else set_field block index value

(** For a field that has held an immediate value since the block was made. *)
let[@inline] initialise block index value =
  store block index ~old:(unused ()) value

let new_block size = if size = 0 then no_elements () else Obj.new_block 0 size

let[@inline] new_log buffer ~size ~entries =
  { buffer; size; length = 0; entries }

let[@inline] first log ~size =
  { mark = Lean_mark.array_local; log; position = 0; size }

let[@inline] root buffer ~size =
  first (new_log buffer ~size ~entries:(no_elements ())) ~size

let create ~capacity = root (new_block capacity) ~size:0

let[@inline] size t = t.size

(** Whether the buffer holds the elements of [t]. *)
let[@inline] is_current t = t.position = t.log.length

(** Whether [t] may update the buffer. At most one array may: one is made from
    the array that may, which no longer can as the log's length or size has
    changed, and neither ever goes back to what it was. *)
let[@inline] may_update t = is_current t && t.size = t.log.size

(** How many entries a log of an array of this size may have. *)
let[@inline] limit ~size = size + 16

(** A new buffer of the given capacity that holds the elements of [t]. *)
let contents t ~capacity =
  let log = t.log in
  let size = t.size in
  let buffer = log.buffer in
  let copy =
    if capacity = Obj.size buffer && may_update t
    then
      (* The fields from [size] on hold immediate values, which need not be
         cleared. *)
      Obj.repr (Array.sub (slots buffer) 0 capacity)
    else if capacity = size
    then Obj.repr (Array.sub (slots buffer) 0 size)
    else
      let copy = new_block capacity in
      Array.blit (slots buffer) 0 (slots copy) 0 size;
      copy
  in
  let entries = log.entries in
  for n = log.length - 1 downto t.position do
    let index : int = Obj.obj (field entries (2 * n)) in
    if index < size then set_field copy index (field entries ((2 * n) + 1))
  done;
  copy

(** Gives [t], whose elements the buffer no longer holds, a buffer and a log of
    its own. *)
let[@inline never] detach t =
  let log =
    new_log (contents t ~capacity:t.size) ~size:t.size ~entries:(no_elements ())
  in
  t.log <- log;
  t.position <- 0

(** The buffer of [t], which holds its elements. *)
let[@inline] buffer t =
  if not (is_current t) then detach t;
  t.log.buffer

(** Marks [t], which only the calling domain can reach, as shared. Nothing may
    update its buffer afterwards: the log says that no array may, and the arrays
    that still use the log only read it and the buffer. A log that says so is
    not written again, so it is left alone here; the array is given another, as
    it also is so that sharing it does not visit what its log recorded. *)
let share t =
  if t.mark != Lean_mark.array_shared
  then (
    let log = t.log in
    if may_update t
    then (
      log.size <- -1;
      if Obj.size log.entries > 0
      then (
        t.log <- new_log log.buffer ~size:(-1) ~entries:(no_elements ());
        t.position <- 0))
    else (
      t.log
        <- new_log
             (contents t ~capacity:t.size)
             ~size:(-1) ~entries:(no_elements ());
      t.position <- 0);
    t.mark <- Lean_mark.array_shared)

(** [index] must be less than the size. *)
let[@inline] get t index = field (buffer t) index

(** Makes room in the log for [count] more entries, which it may have. *)
let[@inline never] extend log ~size ~count =
  let length = log.length in
  let entries =
    new_block (2 * min (limit ~size) (max 8 (2 * (length + count))))
  in
  Array.blit (slots log.entries) 0 (slots entries) 0 (2 * length);
  log.entries <- entries

(** Whether an update of [t] that records [count] entries may happen in its
    buffer; the log has room for them then. The array may have become smaller
    since the log was made, so the limit is that of its size now. *)
let[@inline] in_place t ~count =
  let log = t.log in
  let length = t.position + count in
  may_update t
  && length <= limit ~size:t.size
  &&
  (if 2 * length > Obj.size log.entries then extend log ~size:t.size ~count;
   true)

(** A new log for an update of [t] that cannot happen in its buffer: the array
    is not the one that may update it, or the log or the buffer is full. The
    buffer has room for [capacity] elements. *)
let[@inline never] renew t ~capacity =
  let log = t.log in
  let size = t.size in
  if capacity > size
  then
    new_log
      (contents t ~capacity:((2 * capacity) + 4))
      ~size ~entries:(no_elements ())
  else if may_update t
  then
    (* The log is full, so the next one is likely to fill too. *)
    new_log
      (contents t ~capacity:(Obj.size log.buffer))
      ~size
      ~entries:(new_block (2 * limit ~size))
  else new_log (contents t ~capacity:size) ~size ~entries:(no_elements ())

(** Records that the update numbered [n] wrote at [index], where [old] was. *)
let[@inline] record log n index old =
  let entries = log.entries in
  set_immediate entries (2 * n) (Obj.repr index);
  initialise entries ((2 * n) + 1) old

(** [index] must be less than the size. *)
let set t index value =
  if in_place t ~count:1
  then (
    let log = t.log in
    let position = t.position in
    let buffer = log.buffer in
    let old = field buffer index in
    record log position index old;
    store buffer index ~old value;
    log.length <- position + 1;
    { mark = Lean_mark.array_local;
      log;
      position = position + 1;
      size = t.size
    })
  else
    let log = renew t ~capacity:t.size in
    set_field log.buffer index value;
    first log ~size:t.size

(** [i] and [j] must be less than the size. *)
let swap t i j =
  if i = j
  then t
  else if in_place t ~count:2
  then (
    let log = t.log in
    let position = t.position in
    let buffer = log.buffer in
    let x = field buffer i and y = field buffer j in
    record log position i x;
    record log (position + 1) j y;
    store buffer i ~old:x y;
    store buffer j ~old:y x;
    log.length <- position + 2;
    { mark = Lean_mark.array_local;
      log;
      position = position + 2;
      size = t.size
    })
  else
    let log = renew t ~capacity:t.size in
    let buffer = log.buffer in
    let x = field buffer i and y = field buffer j in
    set_field buffer i y;
    set_field buffer j x;
    first log ~size:t.size

(* The earlier versions of the array do not have the field that [push] writes,
   so it records nothing: the size of the log is what stops them from pushing
   into it as well. *)
let push t value =
  let log = t.log in
  let size = t.size in
  if may_update t && size < Obj.size log.buffer
  then (
    initialise log.buffer size value;
    log.size <- size + 1;
    { mark = Lean_mark.array_local;
      log;
      position = t.position;
      size = size + 1
    })
  else
    let log = renew t ~capacity:(size + 1) in
    initialise log.buffer size value;
    log.size <- size + 1;
    first log ~size:(size + 1)

(** The array must not be empty. *)
let pop t =
  let last = t.size - 1 in
  if in_place t ~count:1
  then (
    let log = t.log in
    let position = t.position in
    let buffer = log.buffer in
    let old = field buffer last in
    record log position last old;
    store buffer last ~old (unused ());
    log.size <- last;
    log.length <- position + 1;
    { mark = Lean_mark.array_local; log; position = position + 1; size = last })
  else
    let log = renew t ~capacity:t.size in
    set_field log.buffer last (unused ());
    log.size <- last;
    first log ~size:last

let make size value =
  let buffer = new_block size in
  if size > 0 then Array.fill (slots buffer) 0 size (slot value);
  root buffer ~size

let init size f =
  let buffer = new_block size in
  for i = 0 to size - 1 do
    initialise buffer i (f i)
  done;
  root buffer ~size

let of_list list =
  let size = List.length list in
  let buffer = new_block size in
  List.iteri (fun i value -> initialise buffer i value) list;
  root buffer ~size

let to_list t =
  let buffer = buffer t in
  let rec go i acc =
    if i < 0 then acc else go (i - 1) (field buffer i :: acc)
  in
  go (t.size - 1) []
