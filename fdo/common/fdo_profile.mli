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

(** An FDO profile: the execution counts of counters ([Fdo_counter.t]) by
    context, the functions that each call site reached ({!call_targets}), and
    the body hash of every function of the profiled build ({!body_status}).

    The counts form a forest of inverse tries over position hashes: each root
    counts a position over all its contexts, and walking down refines it by its
    static context (the positions it was inlined through), then by its dynamic
    one (the calls that led to its function), innermost first. A query counts
    one copy of the code: the executions with exactly the counter's inlining
    stack, not those of copies inlined further into callers. When the querying
    build inlines a call that the profiled build made, the count of that dynamic
    level carries over. *)

type t

(** Raised on I/O or validation errors: by {!load} for the header and indexes,
    and lazily by queries or traversals on malformed trie nodes. *)
exception Error of string

(** {2 Reading and querying} *)

(** Opens a profile and validates its header. The file is memory-mapped when a
    mapper has been registered with {!register_mmap}; otherwise, or if mapping
    fails, it is read into memory. *)
val load : filename:string -> t

type bigstring =
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

(** Registers how {!load} memory-maps files, which needs [Unix]: this library
    does not depend on it. *)
val register_mmap : (string -> bigstring) -> unit

(** What the profile says about a counter's execution count: [lower] is what it
    recorded for exactly this copy, [upper] adds what might also be its
    executions (e.g. paths that lost their dynamic context on the way), and
    [estimate] is the likeliest value in between, when there is a basis for one.
    They agree when the profile has the counter's whole context. A position the
    profile has no root for was never executed if the profiled build had it
    ([0, 0]), and is unknown otherwise ({!unbounded}). *)
module Bound : sig
  type t =
    { lower : float;
      upper : float;
      estimate : float option
    }

  val exact : float -> t

  (** Nothing known: [0, infinity], without estimate. *)
  val unbounded : t

  val is_exact : t -> bool

  (** The bounds of a sum, with an estimate when every term has one. *)
  val add : t -> t -> t

  val sum : t list -> t

  (** Restricted to an interval, with the estimate moved into it. *)
  val within : t -> lower:float -> upper:float -> t

  (** The bounds of a quantity that both bound: their intersection, with the
      lower estimate in it. Bounds that contradict each other (are disjoint)
      yield the lower of them. *)
  val meet : t -> t -> t

  (** As [estimate in lower..upper], rounded. *)
  val print : Format.formatter -> t -> unit
end

val count : t -> Fdo_counter.t -> Bound.t

(** The count recorded for exactly the copy of the counter, 0 if any level of
    its inlining stack is missing. *)
val recorded_count : t -> Fdo_counter.t -> int64

(** Walks the trie from [root] down [context] as far as it has nodes, and
    returns the count of all the paths through the last node: the count of
    [root] refined by as much of [context] as the profile knows. 0 without such
    a root. *)
val count_for_deepest_context :
  t -> root:Fdo_counter.Position_hash.t -> context:Fdo_counter.Hashed.t -> int64

(** Whether the profiled build compiled the function, and with the same body
    hash. [Unknown_function] means that it did not exist; [Changed_body] that
    its interior counters cannot apply. A count of 0 under [Same_body] is a
    measurement. *)
module Body_status : sig
  type t =
    | Unknown_function
    | Same_body
    | Changed_body

  val to_string : t -> string
end

val body_status :
  t ->
  function_:Fdo_counter.Function.t ->
  body_hash:Fdo_counter.Body_hash.t ->
  Body_status.t

(** The entry positions of the functions that calls from the call site (the
    level of the call, without inlining context) reached. *)
val call_targets :
  t -> Fdo_counter.Position.t -> Fdo_counter.Position_hash.t list

(** {2 Traversals}

    In unsigned hash order, for dumps and debugging. They also validate the
    whole profile. *)

module Node : sig
  type t =
    { hash : Fdo_counter.Position_hash.t;  (** Of the edge into the node. *)
      depth : int;  (** 1 for roots. *)
      count : int64;  (** Of the paths through the node. *)
      ending : int64;  (** Of the paths that end at it. *)
      static_below : int64
          (** Of the paths whose static context continues below it. *)
    }
end

(** Pre-order. *)
val iter : t -> f:(Node.t -> unit) -> unit

val iter_bodies :
  t ->
  f:(Fdo_counter.Position_hash.t -> Fdo_counter.Body_hash.t -> unit) ->
  unit

val iter_call_targets :
  t ->
  f:
    (callsite:Fdo_counter.Position_hash.t ->
    callee:Fdo_counter.Position_hash.t ->
    unit) ->
  unit

(** Prints the trie, a node per line indented by depth with its counts, then the
    bodies and the call targets, naming positions with [name]. *)
val print :
  name:(Fdo_counter.Position_hash.t -> string) -> Format.formatter -> t -> unit

(** {2 Writing} *)

module Writer : sig
  type profile := t

  type t

  val create : unit -> t

  (** Adds [count] to every node along [static] then [dynamic], innermost first.
  *)
  val add :
    t ->
    static:Fdo_counter.Hashed.t ->
    dynamic:Fdo_counter.Hashed.t ->
    count:int64 ->
    unit

  (** {!add}, for a counter without dynamic context. *)
  val add_counter : t -> Fdo_counter.t -> count:int64 -> unit

  (** Records the body hash of a function of the profiled build, by the hash of
      its entry position. The first record of a function is kept. *)
  val add_body :
    t -> Fdo_counter.Position_hash.t -> Fdo_counter.Body_hash.t -> unit

  (** Serializes the forest with its indexes. The output is deterministic. *)
  val write : t -> filename:string -> unit

  (** {!write} followed by {!load}, in memory, for tests. *)
  val to_profile : t -> profile
end
