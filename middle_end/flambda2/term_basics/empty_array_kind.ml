(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*            Mark Shinwell and Xavier Clerc, Jane Street Europe          *)
(*                       Guillaume Bury, OCamlPro SAS                     *)
(*                                                                        *)
(*   Copyright 2017--2023 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

type t =
  | Values_or_immediates_or_naked_floats
  | Unboxed_products
  | Naked_float32s
  | Naked_ints
  | Naked_int8s
  | Naked_int16s
  | Naked_int32s
  | Naked_int64s
  | Naked_nativeints
  | Naked_vec128s
  | Naked_vec256s
  | Naked_vec512s
  | Naked_masks

let print ppf t =
  match t with
  | Values_or_immediates_or_naked_floats -> Format.pp_print_string ppf "regular"
  | Unboxed_products -> Format.pp_print_string ppf "Unboxed_products"
  | Naked_float32s -> Format.pp_print_string ppf "Naked_float32s"
  | Naked_ints -> Format.pp_print_string ppf "Naked_ints"
  | Naked_int8s -> Format.pp_print_string ppf "Naked_int8s"
  | Naked_int16s -> Format.pp_print_string ppf "Naked_int16s"
  | Naked_int32s -> Format.pp_print_string ppf "Naked_int32s"
  | Naked_int64s -> Format.pp_print_string ppf "Naked_int64s"
  | Naked_nativeints -> Format.pp_print_string ppf "Naked_nativeints"
  | Naked_vec128s -> Format.pp_print_string ppf "Naked_vec128s"
  | Naked_vec256s -> Format.pp_print_string ppf "Naked_vec256s"
  | Naked_vec512s -> Format.pp_print_string ppf "Naked_vec512s"
  | Naked_masks -> Format.pp_print_string ppf "Naked_masks"

let compare = Stdlib.compare

let of_element_kind t =
  (* This is used for reification, and we don't yet handle unboxed product
     arrays there. *)
  match (t : Flambda_kind.t) with
  | Value | Naked_number Naked_float -> Values_or_immediates_or_naked_floats
  | Naked_number Naked_float32 -> Naked_float32s
  | Naked_number Naked_immediate -> Naked_ints
  | Naked_number Naked_int8 -> Naked_int8s
  | Naked_number Naked_int16 -> Naked_int16s
  | Naked_number Naked_int32 -> Naked_int32s
  | Naked_number Naked_int64 -> Naked_int64s
  | Naked_number Naked_nativeint -> Naked_nativeints
  | Naked_number Naked_vec128 -> Naked_vec128s
  | Naked_number Naked_vec256 -> Naked_vec256s
  | Naked_number Naked_vec512 -> Naked_vec512s
  | Naked_number Naked_mask -> Naked_masks
  | Region | Rec_info ->
    Misc.fatal_errorf
      "Arrays cannot contain elements of kind region or rec_info"

let of_lambda array_kind =
  match (array_kind : Lambda.array_representation) with
  | Array_addr | Array_gc_ignorable
  | Array_elt_layout (Pvalue _)
  | Array_elt_layout (Punboxed_float Unboxed_float64) ->
    Values_or_immediates_or_naked_floats
  | Array_elt_layout (Punboxed_float Unboxed_float32) -> Naked_float32s
  | Array_elt_layout (Punboxed_or_untagged_integer Untagged_int) -> Naked_ints
  | Array_elt_layout (Punboxed_or_untagged_integer Untagged_int8) -> Naked_int8s
  | Array_elt_layout (Punboxed_or_untagged_integer Untagged_int16) ->
    Naked_int16s
  | Array_elt_layout (Punboxed_or_untagged_integer Unboxed_int32) ->
    Naked_int32s
  | Array_elt_layout (Punboxed_or_untagged_integer Unboxed_int64) ->
    Naked_int64s
  | Array_elt_layout (Punboxed_or_untagged_integer Unboxed_nativeint) ->
    Naked_nativeints
  | Array_elt_layout (Punboxed_vector Unboxed_vec128) -> Naked_vec128s
  | Array_elt_layout (Punboxed_vector Unboxed_vec256) -> Naked_vec256s
  | Array_elt_layout (Punboxed_vector Unboxed_vec512) -> Naked_vec512s
  | Array_elt_layout Punboxed_mask -> Naked_masks
  | Array_elt_layout (Punboxed_product _) -> Unboxed_products
  | Array_elt_layout (Psplicevar _ | Ptop | Pbottom | Pvoid) ->
    Misc.fatal_error "Empty_array_kind.of_lambda: invalid element layout"
  | Array_unspecialized ->
    Misc.fatal_error "Empty_array_kind.of_lambda: Array_unspecialized"
