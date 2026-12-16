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
    in place, and the array that was updated becomes a description of how it
    differs from the result, to be turned back into a real array, by copying, if
    it is used again.

    As there, an array that several domains can reach is marked as shared by
    [Lean_share], and is never updated in place afterwards. *)

type ('buffer, 'element) t =
  { mutable mark : Lean_mark.t;
        (** The first field, where [Lean_share] looks for it. *)
    mutable buffer : 'buffer;
        (** The elements, in a buffer that may be longer than the array. Only
            meaningful in a [Root]. *)
    size : int;
    mutable updates : int;
        (** How much the buffer has been updated in place since it was last
            copied. *)
    mutable link : ('buffer, 'element) link
  }

and ('buffer, 'element) link =
  | Root
  | Differs of
      { difference : ('buffer, 'element) difference;
        from : ('buffer, 'element) t
      }

(** How an array differs from the array made from it, which is never shorter. *)
and ('buffer, 'element) difference =
  | Element of
      { index : int;
        value : 'element
      }
  | Shorter  (** Only in size. *)
  | Slice of
      { pos : int;
        saved : 'buffer
      }  (** Has the elements [saved] from [pos]. *)

let[@inline] size t = t.size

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

  (** The marks of an array that one domain can reach, and of one that
      several can. *)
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
      let len = min len (length - pos) in
      let copy = B.create len in
      B.blit buffer pos copy 0 len;
      copy

  let copy_buffer buffer ~size ~capacity =
    let copy = B.create capacity in
    B.blit buffer 0 copy 0 size;
    copy

  let root buffer ~size ~updates : t =
    { mark = B.local; buffer; size; updates; link = Root }

  (** The array of all the elements of [buffer], which must not be used
      afterwards. *)
  let of_buffer buffer = root buffer ~size:(B.length buffer) ~updates:0

  let create ~capacity = root (B.create capacity) ~size:0 ~updates:0

  (** Gives [t], which is not a root, a buffer of its own. *)
  let[@inline never] detach (t : t) =
    let rec find (node : t) differences capacity =
      match node.link with
      | Root -> node, differences, capacity
      | Differs { difference; from } ->
        find from (difference :: differences) (max capacity from.size)
    in
    let from, differences, capacity = find t [] t.size in
    let buffer = copy_buffer from.buffer ~size:from.size ~capacity in
    List.iter
      (fun (difference : (B.t, B.element) difference) ->
        match difference with
        | Element { index; value } -> B.unsafe_set buffer index value
        | Shorter -> ()
        | Slice { pos; saved } -> B.blit saved 0 buffer pos (B.length saved))
      differences;
    t.buffer <- buffer;
    t.updates <- 0;
    t.link <- Root

  (** The buffer of [t], which becomes a root. The buffer may be longer than [t]
      and must not be updated. *)
  let[@inline] buffer (t : t) =
    (match t.link with Root -> () | Differs _ -> detach t);
    t.buffer

  let[@inline] is_shared (t : t) = t.mark == B.shared

  (** Marks [t], which only the calling domain can reach, as shared. *)
  let share (t : t) =
    ignore (buffer t : B.t);
    t.mark <- B.shared

  (** A buffer holding exactly the elements of [t], which must not be updated.
  *)
  let exact_buffer t =
    let buffer = buffer t in
    if B.length buffer = t.size then buffer else sub buffer ~pos:0 ~len:t.size

  (** [index] must be less than the size. *)
  let[@inline] get t index = B.unsafe_get (buffer t) index

  (** The buffer of [t] for updating in place, after which [t] must be made to
      differ from the result. Now and then the buffer is a copy instead, so that
      an array which stays alive does not keep alive an unbounded number of
      differences; then [t] is left alone. *)
  let[@inline] buffer_to_update (t : t) ~capacity ~cost =
    let buffer = buffer t in
    if capacity > B.length buffer
    then
      copy_buffer buffer ~size:t.size ~capacity:((2 * capacity) + 8), 0, false
    else if t.updates > t.size + 16 || is_shared t
    then copy_buffer buffer ~size:t.size ~capacity:(B.length buffer), 0, false
    else buffer, t.updates + cost, true

  let[@inline] differs (t : t) (result : t) difference =
    t.buffer <- B.empty;
    t.link <- Differs { difference; from = result }

  (** [index] must be less than the size. *)
  let set (t : t) index value =
    let buffer, updates, in_place =
      buffer_to_update t ~capacity:t.size ~cost:1
    in
    let old = B.unsafe_get buffer index in
    B.unsafe_set buffer index value;
    let result = root buffer ~size:t.size ~updates in
    if in_place then differs t result (Element { index; value = old });
    result

  let push (t : t) value =
    let buffer, updates, in_place =
      buffer_to_update t ~capacity:(t.size + 1) ~cost:1
    in
    B.unsafe_set buffer t.size value;
    let result = root buffer ~size:(t.size + 1) ~updates in
    if in_place then differs t result Shorter;
    result

  (** The array of the given size, which must not be less than that of [t],
      whose buffer is that of [t] after [write] has set the [len] elements from
      [pos] in it. If those elements would not all be within that size, [t] is
      returned and [write] is not called. *)
  let overwrite (t : t) ~pos ~len ~size write =
    if pos < 0 || len < 0 || size < t.size || pos > size - len
    then t
    else
      let buffer, updates, in_place =
        buffer_to_update t ~capacity:size ~cost:(len + 1)
      in
      let saved =
        if in_place && pos < t.size
        then sub buffer ~pos ~len:(min len (t.size - pos))
        else B.empty
      in
      write buffer;
      let result = root buffer ~size ~updates in
      if in_place then differs t result (Slice { pos; saved });
      result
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
