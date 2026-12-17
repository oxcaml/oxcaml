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

    An array whose buffer has only ever held immediate values, as that of an
    array of small numbers does, is known as such. Its log, and the copy of its
    buffer that a new log comes with, are blocks that the collector neither
    fills when they are made nor looks into, and the copy is made as one of so
    many words is; nothing is kept alive by either.

    An array that several domains can reach is marked as shared by [Lean_share],
    which is what makes it safe to use from them: from then on nothing can
    update its buffer or its log in place, so nothing of it is written after it
    is marked. An array that is not marked belongs to one domain. *)

type log =
  { mutable buffer : Obj.t;
        (** The elements, in a block that may be longer than the arrays. Either
            it is a block of values, and the fields that are not elements of
            any array of the log hold immediate values; or, if [scalars], it may
            be a block that the collector does not look into, and these are not
            initialised. Replaced only by [make_general]. *)
    mutable size : int;
        (** The size of the array that may update the buffer, or -1 if none may.
            With [length] unchanged it only grows. *)
    mutable length : int;  (** How many updates have been recorded. *)
    mutable capacity : int;
        (** How many may be recorded before [entries] has to be replaced or the
            log given up: no more than [entries] has room for, nor than the
            limit for the size of the array. *)
    mutable entries : Obj.t;
        (** For the update numbered [n], the index it wrote at in field [2 * n]
            and the element that was there in the next. A block of values, of
            which each field is written once, having held 0 until then; or, if
            [scalars], one that the collector does not look into, whose fields
            are not initialised. *)
    mutable scalars : bool
        (** Whether every field of the buffer has held immediate values only
            since the buffer was made. It does not become true again. *)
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

(** Stores without the write barrier, which is sound only when the word holds
    an immediate value, or is in a block that the collector does not look into,
    and is given an immediate value: the barrier does nothing then, as it only
    acts on an old value that is a block (which it may have to mark) and on a
    new one that is a young block (which it has to remember). *)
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

(** A block for immediate values only, that the collector does not look into.
    Its fields are not initialised. *)
let new_unscanned size =
  if size = 0 then no_elements () else Obj.new_block Obj.abstract_tag size

(** Copies the first [words] fields of [source], all of them immediate values,
    to [target], which either is a block that the collector does not look into
    or holds immediate values in these fields. As for [set_immediate] there is
    nothing for the write barrier to do, so they are copied as bytes are; and
    should the collector read a field that is half written, what it reads has
    the lowest byte of one immediate value or of the other, and so is one. *)
let[@inline] copy_immediates ~source ~target ~words =
  Bytes.unsafe_blit
    (Obj.obj source : bytes)
    0
    (Obj.obj target : bytes)
    0
    (words * (Sys.word_size / 8))

let[@inline] new_log buffer ~size ~scalars =
  { buffer;
    size;
    length = 0;
    capacity = 0;
    entries = no_elements ();
    scalars
  }

let[@inline] first log ~size =
  { mark = Lean_mark.array_local; log; position = 0; size }

let[@inline] root buffer ~size ~scalars =
  first (new_log buffer ~size ~scalars) ~size

let create ~capacity = root (new_block capacity) ~size:0 ~scalars:true

let[@inline] size t = t.size

(** Whether the buffer holds the elements of [t]. *)
let[@inline] is_current t = t.position = t.log.length

(** Whether [t] may update the buffer. At most one array may: one is made from
    the array that may, which no longer can as the log's length or size has
    changed, and neither ever goes back to what it was. *)
let[@inline] may_update t = is_current t && t.size = t.log.size

(** How many entries a log of an array of this size may have. *)
let[@inline] limit ~size = size + 16

(** A new buffer of the given capacity, which is at least the size of [t], that
    holds the elements of [t]. *)
let contents t ~capacity =
  let log = t.log in
  let size = t.size in
  let buffer = log.buffer in
  let entries = log.entries in
  if log.scalars
  then (
    let copy = new_unscanned capacity in
    copy_immediates ~source:buffer ~target:copy ~words:size;
    for n = log.length - 1 downto t.position do
      let index : int = Obj.obj (field entries (2 * n)) in
      if index < size
      then set_immediate copy index (field entries ((2 * n) + 1))
    done;
    copy)
  else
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
    for n = log.length - 1 downto t.position do
      let index : int = Obj.obj (field entries (2 * n)) in
      if index < size then set_field copy index (field entries ((2 * n) + 1))
    done;
    copy

(** Gives [t], whose elements the buffer no longer holds, a buffer and a log of
    its own. *)
let[@inline never] detach t =
  let log =
    new_log (contents t ~capacity:t.size) ~size:t.size ~scalars:t.log.scalars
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
        t.log <- new_log log.buffer ~size:(-1) ~scalars:log.scalars;
        t.position <- 0))
    else (
      t.log
        <- new_log
             (contents t ~capacity:t.size)
             ~size:(-1) ~scalars:log.scalars;
      t.position <- 0);
    t.mark <- Lean_mark.array_shared)

(** [index] must be less than the size. *)
let[@inline] get t index = field (buffer t) index

(** Applies the limit to the log of an array that has become smaller. *)
let[@inline] restrict log ~size =
  if log.capacity > limit ~size then log.capacity <- limit ~size

(** Makes room in the log of an array of the given size for [count] more
    entries, unless that is more than it may have. *)
let[@inline never] extend log ~size ~count =
  let length = log.length in
  let limit = limit ~size in
  length + count <= limit
  &&
  let capacity = Int.min limit (Int.max 8 (2 * (length + count))) in
  (if log.scalars
   then (
     let entries = new_unscanned (2 * capacity) in
     copy_immediates ~source:log.entries ~target:entries ~words:(2 * length);
     log.entries <- entries)
   else
     let entries = new_block (2 * capacity) in
     Array.blit (slots log.entries) 0 (slots entries) 0 (2 * length);
     log.entries <- entries);
  log.capacity <- capacity;
  true

(** Makes the log of an array of the given size, which may update the buffer,
    one that may record any value, and the buffer one that may hold any. The
    fields of the buffer from the size on are not copied: none of them is an
    element of an array of the log, unless that array was made before a [pop],
    which stored 0 there. *)
let[@inline never] make_general log ~size =
  let entries = new_block (2 * log.capacity) in
  copy_immediates ~source:log.entries ~target:entries ~words:(2 * log.length);
  log.entries <- entries;
  let buffer = log.buffer in
  if Obj.tag buffer <> 0
  then (
    let copy = new_block (Obj.size buffer) in
    copy_immediates ~source:buffer ~target:copy ~words:size;
    log.buffer <- copy);
  log.scalars <- false

(** Whether an update of [t] that records [count] entries may happen in its
    buffer; the log has room for them then. *)
let[@inline] in_place t ~count =
  let log = t.log in
  may_update t
  && (t.position + count <= log.capacity || extend log ~size:t.size ~count)

(** A new log for an update of [t] that cannot happen in its buffer: the array
    is not the one that may update it, or the log or the buffer is full. The
    buffer has room for [capacity] elements. *)
let[@inline never] renew t ~capacity =
  let log = t.log in
  let size = t.size in
  let scalars = log.scalars in
  if capacity > size
  then new_log (contents t ~capacity:((2 * capacity) + 4)) ~size ~scalars
  else if may_update t
  then (
    (* The log is full, so the next one is likely to fill too. *)
    let renewed =
      new_log (contents t ~capacity:(Obj.size log.buffer)) ~size ~scalars
    in
    let capacity = limit ~size in
    renewed.entries
      <- (if scalars
          then new_unscanned (2 * capacity)
          else new_block (2 * capacity));
    renewed.capacity <- capacity;
    renewed)
  else new_log (contents t ~capacity:size) ~size ~scalars

(** Records that the update numbered [n] wrote at [index], where [old] was. If
    the entries are a byte sequence then [old] is an immediate value, and is
    stored as one. *)
let[@inline] record log n index old =
  let entries = log.entries in
  set_immediate entries (2 * n) (Obj.repr index);
  initialise entries ((2 * n) + 1) old

(** To be called before [value] is stored in the buffer, and before what the
    store replaces is recorded. *)
let[@inline] admit (log : log) value =
  if Obj.is_block value && log.scalars then make_general log ~size:log.size

(** Stores [value] at [index] in the buffer, which the array at [position] may
    update, and records what was there in the log, which has room for it. *)
let[@inline never] replace log position index value =
  admit log value;
  let buffer = log.buffer in
  let old = field buffer index in
  record log position index old;
  store buffer index ~old value

(** Does what [set] does when the update cannot happen in the buffer as things
    are. *)
let[@inline never] set_slowly t index value =
  if in_place t ~count:1
  then (
    let log = t.log in
    let position = t.position in
    replace log position index value;
    log.length <- position + 1;
    { mark = Lean_mark.array_local;
      log;
      position = position + 1;
      size = t.size
    })
  else
    let log = renew t ~capacity:t.size in
    admit log value;
    let buffer = log.buffer in
    store buffer index ~old:(field buffer index) value;
    first log ~size:t.size

(** [index] must be less than the size. *)
let set t index value =
  let log = t.log in
  let position = t.position in
  if position = log.length && t.size = log.size && position < log.capacity
  then (
    (* The array may update the buffer and the log has room. *)
    let buffer = log.buffer in
    let old = field buffer index in
    if Obj.is_int value && Obj.is_int old
    then (
      (* The two fields of the log hold immediate values too, as nothing has
         been recorded there yet. *)
      let entries = log.entries in
      set_immediate entries (2 * position) (Obj.repr index);
      set_immediate entries ((2 * position) + 1) old;
      set_immediate buffer index value)
    else replace log position index value;
    log.length <- position + 1;
    { mark = Lean_mark.array_local;
      log;
      position = position + 1;
      size = t.size
    })
  else set_slowly t index value

(** The same for two updates, which exchange the elements at [i] and [j]. *)
let[@inline never] exchange log position i j =
  let buffer = log.buffer in
  let x = field buffer i and y = field buffer j in
  record log position i x;
  record log (position + 1) j y;
  store buffer i ~old:x y;
  store buffer j ~old:y x

let[@inline never] swap_slowly t i j =
  if in_place t ~count:2
  then (
    let log = t.log in
    let position = t.position in
    exchange log position i j;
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
    store buffer i ~old:x y;
    store buffer j ~old:y x;
    first log ~size:t.size

(** [i] and [j] must be less than the size. *)
let swap t i j =
  let log = t.log in
  let position = t.position in
  if i = j
  then t
  else if
    position = log.length && t.size = log.size && position + 1 < log.capacity
  then (
    let buffer = log.buffer in
    let x = field buffer i and y = field buffer j in
    if Obj.is_int x && Obj.is_int y
    then (
      let entries = log.entries in
      set_immediate entries (2 * position) (Obj.repr i);
      set_immediate entries ((2 * position) + 1) x;
      set_immediate entries ((2 * position) + 2) (Obj.repr j);
      set_immediate entries ((2 * position) + 3) y;
      set_immediate buffer i y;
      set_immediate buffer j x)
    else exchange log position i j;
    log.length <- position + 2;
    { mark = Lean_mark.array_local;
      log;
      position = position + 2;
      size = t.size
    })
  else swap_slowly t i j

(* The earlier versions of the array do not have the field that [push] writes,
   so it records nothing: the size of the log is what stops them from pushing
   into it as well. *)
let push t value =
  let log = t.log in
  let size = t.size in
  if may_update t && size < Obj.size log.buffer
  then (
    admit log value;
    initialise log.buffer size value;
    log.size <- size + 1;
    { mark = Lean_mark.array_local;
      log;
      position = t.position;
      size = size + 1
    })
  else
    let log = renew t ~capacity:(size + 1) in
    admit log value;
    initialise log.buffer size value;
    log.size <- size + 1;
    first log ~size:(size + 1)

(** The array must not be empty. *)
let pop t =
  let last = t.size - 1 in
  (* The limit is that of the size that the array is to have. *)
  if t.position < limit ~size:last && in_place t ~count:1
  then (
    let log = t.log in
    let position = t.position in
    let buffer = log.buffer in
    let old = field buffer last in
    record log position last old;
    store buffer last ~old (unused ());
    log.size <- last;
    log.length <- position + 1;
    restrict log ~size:last;
    { mark = Lean_mark.array_local; log; position = position + 1; size = last })
  else
    let log = renew t ~capacity:t.size in
    let buffer = log.buffer in
    store buffer last ~old:(field buffer last) (unused ());
    log.size <- last;
    restrict log ~size:last;
    first log ~size:last

let make size value =
  let buffer = new_block size in
  if size > 0 then Array.fill (slots buffer) 0 size (slot value);
  root buffer ~size ~scalars:(Obj.is_int value)

let init size f =
  let buffer = new_block size in
  let scalars = ref true in
  for i = 0 to size - 1 do
    let value = f i in
    if not (Obj.is_int value) then scalars := false;
    initialise buffer i value
  done;
  root buffer ~size ~scalars:!scalars

let of_list list =
  let size = List.length list in
  let buffer = new_block size in
  let scalars = ref true in
  List.iteri
    (fun i value ->
      if not (Obj.is_int value) then scalars := false;
      initialise buffer i value)
    list;
  root buffer ~size ~scalars:!scalars

let to_list t =
  let buffer = buffer t in
  let rec go i acc =
    if i < 0 then acc else go (i - 1) (field buffer i :: acc)
  in
  go (t.size - 1) []
