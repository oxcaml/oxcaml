(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2019 OCamlPro SAS                                    *)
(*   Copyright 2014--2019 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

type t

(** Print a upwards accumulator to a formatter. *)
val print : Format.formatter -> t -> unit

val create :
  initial_lifted_constants:Lifted_constant_state.t ->
  flow_result:Flow_types.Flow_result.t ->
  compute_slot_offsets:bool ->
  Upwards_env.t ->
  Downwards_acc.t ->
  t

val creation_dacc : t -> Downwards_acc.t

(** Extract the environment component of the given upwards accumulator. *)
val uenv : t -> Upwards_env.t

val code_age_relation : t -> Code_age_relation.t

(** The lifted constants accumulator has two states depending on whether we are
    at toplevel or inside a closure. At toplevel, constants are sorted and can
    be placed. Inside a closure, constants are accumulated unsorted and will be
    moved to the outer downwards accumulator. *)
type lifted_constants =
  ( Lifted_constant_state.Sorted.t,
    Lifted_constant_state.t )
  At_toplevel_or_in_a_closure.t

(** Return the lifted constants state. *)
val lifted_constants : t -> lifted_constants

val fold_lifted_constants :
  lifted_constants -> init:'a -> f:('a -> Lifted_constant.t -> 'a) -> 'a

(** Return the sorted lifted constants for placement. *)
val pop_lifted_constants_for_placement :
  bound_names:Name_occurrences.t -> t -> t * Lifted_constant.t list

(** Return all lifted constants from the accumulator, as well as a new
    accumulator without these constants. Raises a fatal error if called when not
    at toplevel. *)
val pop_all_remaining_lifted_constants_to_place :
  t -> t * Lifted_constant.t list

(** Add a lifted constant to the accumulator. Works in both states. *)
val add_required_lifted_constant : t -> Lifted_constant.t -> t

(** Map the environment component of the given upwards accumulator. *)
val map_uenv : t -> f:(Upwards_env.t -> Upwards_env.t) -> t

(** Replace the environment component of the given upwards accumulator. *)
val with_uenv : t -> Upwards_env.t -> t

val remember_code_for_cmx : t -> Code.t Code_id.Map.t -> t

val all_code : t -> Exported_code.t

val shareable_constants : t -> Symbol.t Static_const.Map.t

(** Note that this only includes uses of value slots in projections. *)
val used_value_slots : t -> Name_occurrences.t

(* CR lmaurer: This is tragic. We can be rid of it once we have PDCE, if I
   understand correctly. *)

val generate_phantom_lets : t -> bool

val are_rebuilding_terms : t -> Are_rebuilding_terms.t

val is_demoted_exn_handler : t -> Continuation.t -> bool

val slot_offsets : t -> Slot_offsets.t Or_unknown.t

val with_slot_offsets : t -> Slot_offsets.t Or_unknown.t -> t

(* Functions to extract specific fields of [flow_result]. *)

val required_names : t -> Name.Set.t

val reachable_code_ids : t -> Flow_types.Reachable_code_ids.t Or_unknown.t

val continuation_param_aliases : t -> Flow_types.Alias_result.t

val mutable_unboxing_result : t -> Flow_types.Mutable_unboxing_result.t

val fdo_orphans : t -> Flow_types.Fdo_orphans_result.t

val set_resimplify : t -> t

val resimplify : t -> bool

val specialization_map : t -> Continuation.t Continuation_callsite_map.t
