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

(** The counters attached to one point of the program, see [Fdo_counter]. The
    counters can represent either a control-flow edge, such as a switch arm, or
    a function entry. Callsites can have at most one counter and hence don't use
    this type. *)

type t

val empty : t

val is_empty : t -> bool

val singleton : Fdo_counter.t -> t

val of_list : Fdo_counter.t list -> t

val to_list : t -> Fdo_counter.t list

(** The union of two counter sets, for points that are merged into one.
    Duplicates are removed. *)
val combine : t -> t -> t

(** [combine] over a list, in order. *)
val union : t list -> t

(** Duplicates created by [f] are removed. *)
val map : (Fdo_counter.t -> Fdo_counter.t) -> t -> t

(** Ignores order. *)
val equal : t -> t -> bool

val print : Format.formatter -> t -> unit

(** The FDO annotation of a function's entry. *)
module Entry : sig
  type annotation = t

  type t =
    { entry_counter : Fdo_counter.t;  (** Of the function itself. *)
      body_hash : Fdo_counter.Body_hash.t;
      annotation : annotation
          (** Other counters at the entry, e.g. reattached orphans. *)
    }

  (** Return [entry_counter] followed by [annotation]. *)
  val counters : t -> annotation

  (** The function that [entry_counter] is the entry of. *)
  val function_ : t -> Fdo_counter.Function.t

  val map : t -> f:(Fdo_counter.t -> Fdo_counter.t) -> t

  val equal : t -> t -> bool

  (** Print [(body_hash:hash entry_counter counter ...)] on one line. *)
  val print : Format.formatter -> t -> unit
end

(** {2 Dumps}

    Annotations are printed as [keyword(...)] on one line so tests can read them
    from dumps. The printers below print nothing when empty or [None], and a
    leading space followed by [keyword(...)] otherwise. *)

module Keyword : sig
  val edge : string

  val callsite : string

  val entry : string

  val fallthrough : string
end

val print_edge : Format.formatter -> t -> unit

(** Print the counters of the edge that a conditional branch falls through to.
*)
val print_fallthrough : Format.formatter -> t -> unit

val print_callsite_counter : Format.formatter -> Fdo_counter.t option -> unit

val print_entry : Format.formatter -> Entry.t option -> unit
