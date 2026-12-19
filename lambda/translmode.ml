(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                    Zesen Qian, Jane Street, London                     *)
(*                                                                        *)
(*   Copyright 2024 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Lambda
open Mode

let transl_locality_mode = function
  | Locality.Const.Global -> alloc_heap
  | Locality.Const.Local -> alloc_local

let transl_ret_mode = function
  | Locality.Const.Global -> not_alloc_stack
  | Locality.Const.Local -> maybe_alloc_stack

let transl_locality_mode_l locality =
  Locality.zap_to_floor_exn locality |> transl_locality_mode

let transl_return_mode_l locality =
  Locality.zap_to_floor_exn locality |> transl_ret_mode

let transl_typed_locality_mode_l mode =
  Typedtree.locality_mode_l_zap_to_floor mode |> transl_locality_mode

let transl_typed_locality_mode_r mode =
  (* r mode are for allocations; [optimise_allocations] should have pushed it
     to ceil and determined; here we push it again just to get the constant. *)
  Typedtree.locality_mode_r_zap_to_ceil mode |> transl_locality_mode

let transl_yielding_mode_l yielding =
  match Yielding.zap_to_floor_exn yielding with
  | Yielding.Const.Unyielding -> Unyielding
  | Yielding.Const.Yielding -> May_yield

let transl_ret_mode mode =
  Typedtree.return_mode_zap_to_floor_exn mode |> transl_ret_mode

let transl_modify_mode locality =
  match Locality.zap_to_floor_exn locality with
  | Global -> modify_heap
  | Local -> modify_maybe_stack

let transl_unique_barrier barrier =
  match Typedtree.Unique_barrier.resolve barrier with
  | Uniqueness.Const.Aliased -> May_be_pushed_down
  | Uniqueness.Const.Unique ->
    (* CR uniqueness: this is a temporary measure to ensure that we can roll
       the compiler without breaking existing code. Once uniqueness is stable,
       we can simplify this to always return [Must_stay_here]. *)
    if
      Language_extension.is_at_least Unique
        Language_extension.maturity_of_unique_for_destruction
    then Must_stay_here
    else assert false

let transl_staticity_mode = function
  | Staticity.Static -> Static
  | Staticity.Dynamic -> Dynamic

let safe_boxing_locality_mode env ~ty ~val_mode =
  match (val_mode : Lambda.locality_mode), ty with
  | Alloc_heap, _ | Alloc_local, None -> alloc_heap
  | Alloc_local, Some ty ->
    (* [At_most_crosses] (assuming that this type could cross) is the safe
       overapproximation here: box locally only if [ty] cannot cross locality,
       whatever the parts of its kind that are not known exactly turn out to
       be. *)
    let crossing =
      Ctype.crossing_of_ty env ~approximation_mode:At_most_crosses ty
    in
    let areality = Crossing.Axis.Comonadic Areality in
    if
      Crossing.Per_axis.le areality
        (Crossing.proj areality Crossing.max)
        (Crossing.proj areality crossing)
    then val_mode
    else alloc_heap
