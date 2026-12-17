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

(** Lean scalar arrays: [ByteArray] and [FloatArray].

    These work as Lean's arrays do here (see [lean_array.ml]): an update happens
    in place, in a buffer that the versions of an array have in common, and what
    it overwrote is recorded in a log that they have in common too. An array
    that is not the one made last is given a buffer of its own if it is used
    again.

    As there, an array that several domains can reach is marked as shared by
    [Lean_share], and nothing of it is written afterwards. *)

type 'buffer log =
  { buffer : 'buffer;  (** The elements; it may be longer than the arrays. *)
    mutable size : int;
        (** The size of the array that may update the buffer, or -1 if none may.
            With [length] unchanged it only grows. *)
    mutable length : int;  (** How many updates have been recorded. *)
    mutable indices : int array;
        (** Where the update of each number wrote. Unless it is empty this is a
            block that the collector does not look into, and what has not been
            written is not initialised. *)
    mutable saved : 'buffer  (** The element that was there. *)
  }

type ('buffer, 'element) t =
  { mutable mark : Lean_mark.t;
        (** The first field, where [Lean_share] looks for it. *)
    mutable log : 'buffer log;
    mutable position : int;
        (** The length that the log had when the array was made. While it has
            that length the buffer holds the elements of the array, and the
            array may update it if the log has its size as well. *)
    size : int
  }

let[@inline] size t = t.size

(** Room for the indices of [count] updates. The collector neither fills the
    block nor looks into it, which is sound as integers are all that is ever
    stored there, without a write barrier as for any [int array]. *)
let new_indices count : int array =
  if count = 0 then [||] else Obj.obj (Obj.new_block Obj.abstract_tag count)

(** Copies the first [count] of [source] to [target]. They are copied as bytes
    are: [Array.blit] would apply the write barrier to what [target] holds,
    which is not initialised. *)
let copy_indices ~(source : int array) ~(target : int array) ~count =
  Bytes.unsafe_blit
    (Obj.magic source : bytes)
    0
    (Obj.magic target : bytes)
    0
    (count * (Sys.word_size / 8))

module type Buffer = sig
  @@ portable
  type t

  type element

  val empty : t

  val create : int -> t

  val length : t -> int

  val unsafe_get : t -> int -> element

  val unsafe_set : t -> int -> element -> unit

  val blit : t -> int -> t -> int -> int -> unit

  (** How many entries a log of an array of this size may have: what they take
      is in proportion to what the elements do. *)
  val limit : size:int -> int

  (** The marks of an array that one domain can reach, and of one that several
      can. *)
  val local : Lean_mark.t

  val shared : Lean_mark.t
end

module Make (B : Buffer) = struct
  type buffer = B.t

  type element = B.element

  type nonrec t = (B.t, B.element) t

  (** The elements of [buffer] from [pos], at most [len] of them: whatever the
      two are, nothing outside [buffer] is read. *)
  let sub buffer ~pos ~len =
    let length = B.length buffer in
    if pos < 0 || pos >= length || len <= 0
    then B.empty
    else
      let len = Int.min len (length - pos) in
      let copy = B.create len in
      B.blit buffer pos copy 0 len;
      copy

  let[@inline] new_log buffer ~size : B.t log =
    { buffer; size; length = 0; indices = [||]; saved = B.create 0 }

  let[@inline] first log ~size : t = { mark = B.local; log; position = 0; size }

  let[@inline] root buffer ~size = first (new_log buffer ~size) ~size

  (** The array of all the elements of [buffer], which must not be used
      afterwards. *)
  let of_buffer buffer = root buffer ~size:(B.length buffer)

  let create ~capacity = root (B.create capacity) ~size:0

  (** Whether the buffer holds the elements of [t]. *)
  let[@inline] is_current (t : t) = t.position = t.log.length

  (** Whether [t] may update the buffer. At most one array may: see
      [lean_array.ml]. *)
  let[@inline] may_update (t : t) = is_current t && t.size = t.log.size

  (** A new buffer of the given capacity that holds the elements of [t]. *)
  let contents (t : t) ~capacity =
    let log = t.log in
    let size = t.size in
    let copy = B.create capacity in
    B.blit log.buffer 0 copy 0 size;
    for n = log.length - 1 downto t.position do
      let index = Array.unsafe_get log.indices n in
      if index < size then B.unsafe_set copy index (B.unsafe_get log.saved n)
    done;
    copy

  (** Gives [t], whose elements the buffer no longer holds, a buffer and a log
      of its own. *)
  let[@inline never] detach (t : t) =
    let log = new_log (contents t ~capacity:t.size) ~size:t.size in
    t.log <- log;
    t.position <- 0

  (** The buffer of [t], which holds its elements. It may be longer than [t] and
      must not be updated. *)
  let[@inline] buffer (t : t) =
    if not (is_current t) then detach t;
    t.log.buffer

  (** Marks [t], which only the calling domain can reach, as shared: see
      [lean_array.ml]. *)
  let share (t : t) =
    if t.mark != B.shared
    then (
      let log = t.log in
      if may_update t
      then (
        log.size <- -1;
        if Array.length log.indices > 0
        then (
          t.log <- new_log log.buffer ~size:(-1);
          t.position <- 0))
      else (
        t.log <- new_log (contents t ~capacity:t.size) ~size:(-1);
        t.position <- 0);
      t.mark <- B.shared)

  (** A buffer holding exactly the elements of [t], which must not be updated.
  *)
  let exact_buffer t =
    let buffer = buffer t in
    if B.length buffer = t.size then buffer else sub buffer ~pos:0 ~len:t.size

  (** [index] must be less than the size. *)
  let[@inline] get t index = B.unsafe_get (buffer t) index

  (** Makes room in the log for [count] more entries, if it may have them. *)
  let[@inline never] extend (log : B.t log) ~size ~count =
    let limit = B.limit ~size in
    let length = log.length in
    length + count <= limit
    &&
    let capacity = Int.min limit (Int.max 8 (2 * (length + count))) in
    let indices = new_indices capacity in
    copy_indices ~source:log.indices ~target:indices ~count:length;
    let saved = B.create capacity in
    B.blit log.saved 0 saved 0 length;
    log.indices <- indices;
    log.saved <- saved;
    true

  (** Whether an update of [t] that records [count] entries may happen in its
      buffer. *)
  let[@inline] in_place (t : t) ~count =
    let log = t.log in
    may_update t
    && (t.position + count <= Array.length log.indices
       || extend log ~size:t.size ~count)

  (** A new log for an update of [t] that cannot happen in its buffer: the array
      is not the one that may update it, or the log or the buffer is full. The
      buffer has room for [capacity] elements. *)
  let[@inline never] renew (t : t) ~capacity : B.t log =
    let log = t.log in
    let size = t.size in
    if capacity > size
    then new_log (contents t ~capacity:((2 * capacity) + 8)) ~size
    else if may_update t
    then
      (* The log is full, so the next one is likely to fill too. *)
      let limit = B.limit ~size in
      { buffer = contents t ~capacity:(B.length log.buffer);
        size;
        length = 0;
        indices = new_indices limit;
        saved = B.create limit
      }
    else new_log (contents t ~capacity:size) ~size

  (** Does what [set] does when the update cannot happen in the buffer as things
      are. *)
  let[@inline never] set_slowly (t : t) index value : t =
    if in_place t ~count:1
    then (
      let log = t.log in
      let position = t.position in
      let buffer = log.buffer in
      Array.unsafe_set log.indices position index;
      B.unsafe_set log.saved position (B.unsafe_get buffer index);
      B.unsafe_set buffer index value;
      log.length <- position + 1;
      { mark = B.local; log; position = position + 1; size = t.size })
    else
      let log = renew t ~capacity:t.size in
      B.unsafe_set log.buffer index value;
      first log ~size:t.size

  (** [index] must be less than the size. *)
  let set (t : t) index value : t =
    let log = t.log in
    let position = t.position in
    let indices = log.indices in
    if
      position = log.length && t.size = log.size
      && position < Array.length indices
    then (
      (* The array may update the buffer and the log has room. *)
      let buffer = log.buffer in
      Array.unsafe_set indices position index;
      B.unsafe_set log.saved position (B.unsafe_get buffer index);
      B.unsafe_set buffer index value;
      log.length <- position + 1;
      { mark = B.local; log; position = position + 1; size = t.size })
    else set_slowly t index value

  (* The earlier versions of the array do not have the element that [push]
     writes, so it records nothing: the size of the log is what stops them from
     pushing into it as well. *)
  let push (t : t) value : t =
    let log = t.log in
    let size = t.size in
    if may_update t && size < B.length log.buffer
    then (
      B.unsafe_set log.buffer size value;
      log.size <- size + 1;
      { mark = B.local; log; position = t.position; size = size + 1 })
    else
      let log = renew t ~capacity:(size + 1) in
      B.unsafe_set log.buffer size value;
      log.size <- size + 1;
      first log ~size:(size + 1)

  (** The array of the given size, which must not be less than that of [t],
      whose buffer is that of [t] after [write] has set the [len] elements from
      [pos] in it. If those elements would not all be within that size, [t] is
      returned and [write] is not called. *)
  let overwrite (t : t) ~pos ~len ~size write : t =
    if
      pos < 0 || len < 0 || size < t.size
      || pos > size - len
      || (len = 0 && size = t.size)
    then t
    else
      (* How many elements of [t] are overwritten: only those are recorded. *)
      let count = Int.max 0 (Int.min (pos + len) t.size - pos) in
      if in_place t ~count && size <= B.length t.log.buffer
      then (
        let log = t.log in
        let position = t.position in
        let buffer = log.buffer in
        for n = 0 to count - 1 do
          Array.unsafe_set log.indices (position + n) (pos + n)
        done;
        B.blit buffer pos log.saved position count;
        write buffer;
        log.size <- size;
        log.length <- position + count;
        { mark = B.local; log; position = position + count; size })
      else
        let log = renew t ~capacity:size in
        write log.buffer;
        log.size <- size;
        first log ~size
end

module Byte_array = Make (struct
  type t = bytes

  type element = char

  let empty = Bytes.empty

  let create = Bytes.create

  let length = Bytes.length

  let unsafe_get = Bytes.unsafe_get

  let unsafe_set = Bytes.unsafe_set

  let blit = Bytes.unsafe_blit

  let limit ~size = (size / 8) + 16

  let local = Lean_mark.byte_array_local

  let shared = Lean_mark.byte_array_shared
end)

module Float_array = Make (struct
  type t = floatarray

  type element = float

  let empty = Float.Array.create 0

  let create = Float.Array.create

  let length = Float.Array.length

  let unsafe_get = Float.Array.unsafe_get

  let unsafe_set = Float.Array.unsafe_set

  let blit = Float.Array.blit

  let limit ~size = size + 16

  let local = Lean_mark.float_array_local

  let shared = Lean_mark.float_array_shared
end)

(* What the interface gives of each kind of array. *)
module type S = sig
  type buffer

  type element

  type nonrec t = (buffer, element) t

  val of_buffer : buffer -> t @@ portable

  val create : capacity:int -> t @@ portable

  val buffer : t -> buffer @@ portable

  val exact_buffer : t -> buffer

  val get : t -> int -> element @@ portable

  val set : t -> int -> element -> t

  val push : t -> element -> t

  val overwrite : t -> pos:int -> len:int -> size:int -> (buffer -> unit) -> t

  val share : t -> unit @@ portable
end
