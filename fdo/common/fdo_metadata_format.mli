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

    The section consists of one fragment per compilation unit, concatenated by
    the linker:

    {v
    fragment:
      "FDOM"            4 bytes
      length            u64    bytes after this field, to skip the fragment
      version           uleb
      functions         uleb n, then n x function
      bodies            uleb n, then n x (function hash u32, body hash u32)
      names             uleb n, then n x (hash u32, .debug_str offset u32)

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

    In each function, the previous counter starts empty and is updated by each
    entry that carries a counter, in metadata order (see [Counter_sharing]). A
    call's return address is its address plus its length, so returns need no
    separate entries. The names table is populated only with
    [-fdo-metadata-names]. *)

val section_name : string

val magic : string

val version : int

(** What an [Entry.t] says about the instruction at its address. *)
module Action : sig
  (** ['address] is [Asm_targets.Asm_label.t] in the encoder and [int64] in the
      decoder. *)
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
        (** Counts when the call executes. The callee returns to
            [return_address]. *)
    | Count_tail_call of Fdo_counter.Hashed.t
        (** Counts when the tail call executes. *)
    | Count_indirect_jump of
        { target : 'address;
          counter : Fdo_counter.Hashed.t
        }  (** Counts when the jump lands at [target]. *)
    | Unwind_to_handler
        (** The start of an exception handler (the target of a raise). *)

  val counter : _ t -> Fdo_counter.Hashed.t option

  (** Return whether the action applies when the instruction branches. *)
  val on_taken : _ t -> bool

  (** Return whether the action applies when the instruction executes without
      branching. *)
  val on_fallthrough : _ t -> bool

  (** Encode an action and its [shared] bit (see [Counter_sharing]) as a flags
      byte. *)
  val to_flags : _ t -> shared:bool -> int

  (** Decode a flags byte into an action, calling the relevant reader callbacks
      in wire order. Returns [None] for an invalid flags byte. *)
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

  (** Return the function's entry position hash, if any. *)
  val entry : _ t -> Fdo_counter.Position_hash.t option

  val contains : int64 t -> int64 -> bool
end

(** The contents of a metadata fragment or of the whole section. *)
type 'address t =
  { functions : 'address Function.t list;  (** In metadata order. *)
    body_hashes : Fdo_counter.Body_hash.t Fdo_counter.Position_hash.Tbl.t;
        (** The body hash of every compiled instrumented function, by the hash
            of its entry position, including those that never run: a profile
            then knows that they are cold rather than unknown. *)
    names : string Fdo_counter.Position_hash.Tbl.t
  }

(** Delta encoding of a counter relative to the previous counter. *)
module Counter_sharing : sig
  type t =
    { drop : int;
          (** Number of innermost hashes to drop from the previous counter. *)
      push : Fdo_counter.Hashed.t
          (** Hashes to prepend to the remaining hashes, innermost first. *)
    }

  (** Initial value of [previous] at the start of a function. *)
  val initial : Fdo_counter.Hashed.t

  (** Compute the delta encoding of a counter relative to [previous], reusing as
      many outer hashes as possible. *)
  val diff : previous:Fdo_counter.Hashed.t -> Fdo_counter.Hashed.t -> t

  (** Reconstruct a counter from its delta encoding relative to [previous].
      Returns [None] if [previous] has fewer than [drop] hashes. *)
  val apply : previous:Fdo_counter.Hashed.t -> t -> Fdo_counter.Hashed.t option

  (** Return the [previous] counter to use for the entry following an action. *)
  val next : previous:Fdo_counter.Hashed.t -> _ Action.t -> Fdo_counter.Hashed.t
end
