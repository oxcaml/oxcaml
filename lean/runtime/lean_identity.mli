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

(** Numbers that identify objects, which the collector may move. *)

(** A number that identifies the block for as long as it lives, the same in
    every domain. *)
val id : Obj.t -> int

module For_testing : sig
  (** Runs the function with requests that never bring the index of addresses up
      to date: one that finds it out of date looks through the entries, as when
      other domains make the collector compact faster than the index can follow.
      This changes a setting of the whole process: use it only while no other
      domain makes requests. *)
  val without_index : (unit -> 'a) -> 'a
end

(** A table from blocks to values, for one traversal by one domain. It holds on
    to its keys. *)
module Map : sig
  (** A table whose values are of type ['a]. *)
  type 'a t

  (** A new, empty table. *)
  val create : unit -> 'a t

  (** The value of the key, which is compared with the keys of the table by
      physical equality, or [None] if it is not in the table. *)
  val find : 'a t -> Obj.t -> 'a option

  (** Adds a key that is not in the table. *)
  val add : 'a t -> Obj.t -> 'a -> unit
end
