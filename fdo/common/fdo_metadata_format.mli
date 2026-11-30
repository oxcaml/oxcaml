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

(** The format of the [".debug_fdo_metadata"] section, shared by its encoder
    ([Fdo_metadata_encode]) and its decoder.

    The section is a concatenation of fragments, one per compilation unit (the
    linker concatenates them):

    {v
    fragment:
      "FDOM"            4 bytes
      length            u64    bytes after this field, to skip the fragment
      version           uleb
      functions         uleb n, then n x function
      bodies            uleb n, then n x (function hash u32, body hash u32)
      names             uleb n, then n x (hash u32, .debug_str offset u32)
      dropped           uleb n, then n x (reason u8, counter with s = 0)

    function:
      start             u64    absolute address
      length            uleb   bytes of code
      entries           uleb n, then n x entry   (not sorted by offset)

    entry:
      offset            uleb   from the function's start
      flags             u8
      operand           uleb   by action, see below
      counter                  if the action has one, see below

    flags:
       7        4  3  2     0
      +----------+--+--------+
      |0  0  0  0|s | action |   s: the counter is shared (see below)
      +----------+--+--------+

      action                code  operand
      Count_taken             0
      Count_fallthrough       1
      Count_executed          2
      Count_call              3   call length
      Count_tail_call         4
      Count_indirect_jump     5   target offset from the function's start
      Unwind_to_handler       6   (and no counter, s = 0)

    counter, innermost position first:
      s = 0:            uleb n, then n x hash u32
      s = 1:            uleb drop, uleb n, then n x hash u32, put in front of
                        the previous counter without its [drop] innermost
                        hashes
    v}

    The previous counter starts empty in each function and is that of the last
    entry that had one, in metadata order (see [Counter_sharing]). A call's
    return address is its address plus its length, so returns need no entries.
    The names are recorded with [-fdo-metadata-names] and the dropped counters
    with [-fdo-metadata-dropped-counters]; the tables are empty otherwise. *)

val section_name : string

val magic : string

val version : int

(** What a decoder does when the instruction at an entry's address executes.
    Every counter is the complete stack of the counter within its function
    (static context); the decoder appends the dynamic context of the callers.
    ['address] is how addresses are represented: as labels in the encoder, as
    integers in the decoder. *)
module Action : sig
  type 'address t =
    | Count_taken of Fdo_counter.Hashed.t
        (** Counts when the instruction branches. *)
    | Count_fallthrough of Fdo_counter.Hashed.t
        (** Counts when the instruction executes without branching. *)
    | Count_executed of Fdo_counter.Hashed.t
        (** Counts whenever the instruction executes. *)
    | Count_call of
        { return_address : 'address;
          counter : Fdo_counter.Hashed.t
        }
        (** Counts the call, and pushes a frame of dynamic context that a return
            to [return_address] pops. *)
    | Count_tail_call of Fdo_counter.Hashed.t
        (** Counts the call, and extends the dynamic context without a frame to
            return to. *)
    | Count_indirect_jump of
        { target : 'address;
          counter : Fdo_counter.Hashed.t
        }  (** Counts when the jump lands at [target]. *)
    | Unwind_to_handler
        (** An exception handler: unwinds the dynamic context to the nearest
            frame pushed by a call in the handler's machine function, or clears
            it if there is none. *)

  val counter : _ t -> Fdo_counter.Hashed.t option

  (** Whether the action applies when the instruction branches. *)
  val on_taken : _ t -> bool

  (** Whether the action applies when the instruction executes without
      branching. *)
  val on_fallthrough : _ t -> bool

  (** The flags byte of an entry with the action, whose counter is [shared] (see
      [Counter_sharing]) or not. *)
  val to_flags : _ t -> shared:bool -> int

  (** The action of an entry whose flags byte is [flags], reading its operand
      with [return_address] or [target] and then its counter with [counter].
      [None] for a byte that is no valid flags. *)
  val of_flags :
    int ->
    return_address:(unit -> 'address) ->
    target:(unit -> 'address) ->
    counter:(shared:bool -> Fdo_counter.Hashed.t) ->
    'address t option
end

(** An instruction with an action. *)
module Entry : sig
  type 'address t =
    { address : 'address;
      action : 'address Action.t
    }
end

module Function : sig
  type 'address t =
    { start : 'address;
      finish : 'address;  (** The address just after the function's code. *)
      entries : 'address Entry.t list  (** In metadata order. *)
    }

  (** The entry position of the function itself (without inlining context), if
      its entry has a counter. *)
  val entry : _ t -> Fdo_counter.Position_hash.t option

  (** Whether the address is in the function's code. *)
  val contains : int64 t -> int64 -> bool
end

(** What the section records, of a fragment or of the whole section. *)
type 'address t =
  { functions : 'address Function.t list;  (** In metadata order. *)
    body_hashes : Fdo_counter.Body_hash.t Fdo_counter.Position_hash.Tbl.t;
        (** The body hash of every compiled instrumented function, by the hash
            of its entry position. *)
    names : string Fdo_counter.Position_hash.Tbl.t;
    dropped : (Fdo_dropped_counters.Reason.t * Fdo_counter.Hashed.t) list
        (** In metadata order. *)
  }

(** The encoding of a counter relative to the previous one, see above. *)
module Counter_sharing : sig
  type t =
    { drop : int;
          (** The number of innermost hashes of the previous counter to drop. *)
      push : Fdo_counter.Hashed.t
          (** The hashes to put in front of the rest, innermost first. *)
    }

  (** The previous counter of the first entry of a function. *)
  val initial : Fdo_counter.Hashed.t

  (** The sharing that encodes [counter] after [previous], keeping as many of
      its outer hashes as possible. *)
  val diff : previous:Fdo_counter.Hashed.t -> Fdo_counter.Hashed.t -> t

  (** The counter that [t] encodes after [previous]; [None] if [previous] has
      fewer than [drop] hashes. *)
  val apply : previous:Fdo_counter.Hashed.t -> t -> Fdo_counter.Hashed.t option

  (** The previous counter of the entry after one with this action. *)
  val next : previous:Fdo_counter.Hashed.t -> _ Action.t -> Fdo_counter.Hashed.t
end
