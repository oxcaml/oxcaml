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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Numbers that identify objects, even though the collector may move them. *)

(** A number that identifies the block for as long as the block is alive. The
    number is the same in every domain. *)
val id : Obj.t -> int

(** For the tests of this module. *)
module For_testing : sig
  (** Runs the function in a mode in which requests never bring the index of
      addresses up to date. A request that finds the index out of date searches
      the entries one by one instead, as happens when other domains cause
      compactions faster than the index can keep up. This applies to [id], and
      to the tables of [Map] that are created while the function runs. It
      changes a process-wide setting, so it must only be used while no other
      domain makes requests. *)
  val without_index : (unit -> 'a) -> 'a
end

(** A table from blocks to values, for a single traversal by a single domain.
    The table keeps its keys alive. *)
module Map : sig
  (** A table whose values are of type ['a]. *)
  type 'a t

  (** A new, empty table. *)
  val create : unit -> 'a t

  (** The value bound to the key, or [None] if the key is not in the table. Keys
      are compared by physical equality. *)
  val find : 'a t -> Obj.t -> 'a option

  (** Adds a key that is not in the table. *)
  val add : 'a t -> Obj.t -> 'a -> unit
end
