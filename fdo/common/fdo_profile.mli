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

(** An FDO profile represents execution counts for certain locations in code
    (labelled via [Fdo_counter.t]s). The counts form a forest of inverse tries
    over positions where deeper vertices contain more context. It can be queried
    via {!count}. It also contains information about the functions that each
    call site reached ({!call_targets}) and the body hash of every function of
    the profiled build ({!body_status}). *)

type t

(** Raised when a profile can't be read or is malformed. {!load} checks the
    header. The rest is checked as it is read. *)
exception Error of string

(** Opens a profile and validates its header. The file is memory-mapped when a
    mapper has been registered with {!register_mmap}. Otherwise (or if mapping
    fails), we fall back to reading into memory. *)
val load : filename:string -> t

type bigstring =
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

(** Registers how {!load} memory-maps files. This is separate to not force this
    library to depend on [Unix]. *)
val register_mmap : (string -> bigstring) -> unit

(** A range of execution counts with an optional estimate. *)
module Bound : sig
  type t =
    { lower : float;
      upper : float;
      estimate : float option
    }

  val exact : float -> t

  (** A bound with no information. *)
  val unbounded : t

  (** Prints [t] as [estimate in lower..upper], rounded to integers. *)
  val print : Format.formatter -> t -> unit
end

(** Count of all executions at the given counter in any context starting with
    its inlining stack (which can actually include both inlined and actual
    calls). [Bound.t] accounts for lost / missing context. *)
val count : t -> Fdo_counter.t -> Bound.t

module Body_status : sig
  type t =
    | Unknown_function  (** Didn't exist in the instrumented code. *)
    | Same_body  (** Function and body hash found. *)
    | Changed_body  (** Function is found but its body hash is different. *)

  val to_string : t -> string
end

val body_status :
  t ->
  function_:Fdo_counter.Function.t ->
  body_hash:Fdo_counter.Body_hash.t ->
  Body_status.t

(** Given a callsite counter, list all the entry positions reached via that call
    with their corresponding counts. *)
val call_targets :
  t -> Fdo_counter.t -> (Fdo_counter.Position_hash.t * Bound.t) list

(** Prints the tries, body hashes and call targets, formatting positions with
    [name]. *)
val print :
  name:(Fdo_counter.Position_hash.t -> string) -> Format.formatter -> t -> unit

module Writer : sig
  type profile := t

  type t

  val create : unit -> t

  val add : t -> Fdo_counter.Hashed.t -> count:int64 -> unit

  val add_body :
    t -> entry:Fdo_counter.Position_hash.t -> Fdo_counter.Body_hash.t -> unit

  val write : t -> filename:string -> unit

  module For_testing : sig
    val to_profile : t -> profile
  end
end
