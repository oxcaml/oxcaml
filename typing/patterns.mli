(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*          Gabriel Scherer, projet Partout, INRIA Paris-Saclay           *)
(*          Thomas Refis, Jane Street Europe                              *)
(*                                                                        *)
(*   Copyright 2019 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Asttypes
open Typedtree
open Types
open Data_types

val omega : pattern
(** aka. "Tpat_any" or "_"  *)

val omegas : int -> pattern list
(** [List.init (fun _ -> omega)] *)

val omega_list : 'a list -> pattern list
(** [List.map (fun _ -> omega)] *)

module Non_empty_row : sig
  type 'a t = 'a * Typedtree.pattern list

  val of_initial : Typedtree.pattern list -> Typedtree.pattern t
  (** 'assert false' on empty rows *)

  val map_first : ('a -> 'b) -> 'a t -> 'b t
end

(** Slice patterns match the elements of a slice with an optional rest slice
    between them. *)
module Slice : sig
  (** The structure of a slice pattern *)
  type shape =
    | Closed of int  (** slices of exactly this length *)
    | Open of { prefix : int; suffix : int }
        (** [prefix] elements, a rest of any length, then [suffix] elements *)

  val shape : slice_pattern -> shape

  (** The number of element patterns of this shape *)
  val arity : shape -> int

  (** [of_patterns shape ps]: the slice pattern of this shape with the element
      patterns [ps] *)
  val of_patterns : shape -> pattern list -> slice_pattern

  (** [disjoint k1 k2]: whether no slice matches both shapes *)
  val disjoint : shape -> shape -> bool

  (** [covered_by d h]: whether a slice pattern of shape [h] matches all slices
      of shape [d]. For example:
      {[
        covered_by (Closed 3) (Open {1; 1}) = true
        covered_by (Open {1; 0}) (Open {0; 1}) = false
        covered_by (Open {0; 1}) (Open {0; 0}) = true
      ]} *)
  val covered_by : shape -> shape -> bool

  (** [args d h ps]: the arguments of a slice pattern of shape [h] with
      element patterns [ps] for slices of a shape [d] covered by [h]: its
      prefix, then wildcards for the elements between its prefix and suffix,
      then its suffix. *)
  val args : shape -> shape -> pattern list -> pattern list
end

module Simple : sig
  type view = [
    | `Any
    | `Constant of constant
    | `Unboxed_unit
    | `Unboxed_bool of bool
    | `Tuple of (string option * pattern * Jkind.sort) list
    | `Unboxed_tuple of (string option * pattern * Jkind.sort) list
    | `Construct of
        Longident.t loc * constructor_description * constructor_representation
        * (Jkind.sort * pattern) list
    | `Variant of label * pattern option * row_desc ref
    | `Record of
        (Longident.t loc * label_description * pattern) list
        * record_representation * closed_flag
    | `Record_unboxed_product of
        (Longident.t loc * unboxed_label_description * pattern) list
        * record_unboxed_product_representation * closed_flag
    | `Array of mutability * Jkind.sort * pattern list
    | `Addr of mutability * Jkind.sort * pattern
    | `Slice of mutability * Jkind.sort * slice_pattern
      (** A slice pattern. [Simple] pattern heads cannot bind variables; a slice
          pattern that binds the rest to a variable is [General] (see
          [`Slice_rest]) instead. *)
    | `Lazy of pattern
  ]
  type pattern = view pattern_data

  val omega : [> view ] pattern_data
end

module Half_simple : sig
  type view = [
    | Simple.view
    | `Or of pattern * pattern * row_desc option
  ]
  type pattern = view pattern_data
end

module General : sig
  type view = [
    | Half_simple.view
    | `Var of
        Ident.t * string loc * Uid.t * Jkind.Sort.t * Mode.With_regionality.l
    | `Fun_layout of Ident.t * string loc * Uid.t
                   * Jkind.Sort.t * Mode.With_regionality.l * Types.Lpoly.t
    | `Alias of
        pattern
        * Ident.t
        * string loc
        * Uid.t
        * Jkind.Sort.t
        * Mode.With_regionality.l
        * Types.type_expr
    | `Deref of
        pattern option
        * Ident.t
        * string loc
        * Uid.t
        * Jkind.Sort.t
        * Mode.With_regionality.l
        * Types.type_expr
    | `Slice_rest of
        mutability * Jkind.sort * pattern list * slice_rest_var * pattern list
        (** A slice pattern whose rest is bound to a variable. A slice pattern
            that does not bind the rest is [Simple] (see also [`Slice]). *)
  ]
  type pattern = view pattern_data

  val view : Typedtree.pattern -> pattern
  val erase : [< view ] pattern_data -> Typedtree.pattern

  val strip_vars : pattern -> Half_simple.pattern
end

module Head : sig
  type desc =
    | Any
    | Construct of
        constructor_description * constructor_representation * Jkind.sort list
    | Constant of constant
    | Unboxed_unit
    | Unboxed_bool of bool
    | Tuple of (string option * Jkind.sort) list
    | Unboxed_tuple of (string option * Jkind.sort) list
    | Record of
        label_description list * record_representation
    | Record_unboxed_product of
        unboxed_label_description list *
        record_unboxed_product_representation
    | Variant of
        { tag: label; has_arg: bool;
          cstr_row: row_desc ref;
          type_row : unit -> row_desc; }
          (* the row of the type may evolve if [close_variant] is called,
             hence the (unit -> ...) delay *)
    | Array of mutability * Jkind.sort * int
    | Addr of mutability * Jkind.sort
    | Slice of { mutability : mutability; sort : Jkind.sort;
                 shape : Slice.shape }
    | Lazy

  type t = desc pattern_data

  val arity : t -> int

  (** [deconstruct p] returns the head of [p] and the list of sub patterns.

      @raise [Invalid_arg _] if [p] is an or- or an exception-pattern.  *)
  val deconstruct : Simple.pattern -> t * pattern list

  (** reconstructs a pattern, putting wildcards as sub-patterns. *)
  val to_omega_pattern : t -> pattern

  val omega : t

end
