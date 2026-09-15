(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*           Nathanaëlle Courant, Pierre Chambart, OCamlPro               *)
(*                                                                        *)
(*   Copyright 2024 OCamlPro SAS                                          *)
(*   Copyright 2024 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

module Unboxed_fields : sig
  type 'a u =
    | Not_unboxed of 'a
    | Unboxed of 'a t

  and 'a t = 'a u Field.Map.t

  val print :
    (Format.formatter -> 'a -> unit) -> Format.formatter -> 'a t -> unit

  val fold_with_kind : (Flambda_kind.t -> 'a -> 'b -> 'b) -> 'a t -> 'b -> 'b

  val map : ('a -> 'b) -> 'a t -> 'b t

  val map_u : ('a -> 'b) -> 'a u -> 'b u

  val fold2_subset : ('a -> 'b -> 'c -> 'c) -> 'a t -> 'b t -> 'c -> 'c

  val fold2_subset_u : ('a -> 'b -> 'c -> 'c) -> 'a u -> 'b u -> 'c -> 'c

  val fold2_subset_with_kind :
    (Flambda_kind.t -> 'a -> 'b -> 'c -> 'c) -> 'a t -> 'b t -> 'c -> 'c

  val equal_shape : 'a t -> 'b t -> bool

  val ids_for_export : ('a -> Ids_for_export.t) -> 'a t -> Ids_for_export.t

  val apply_renaming : ('a -> Renaming.t -> 'a) -> 'a t -> Renaming.t -> 'a t
end

type unboxed = Variable.t Unboxed_fields.t

module Changed_representation : sig
  type t =
    | Block_representation of
        (int * Flambda_primitive.Block_access_kind.t) Unboxed_fields.t * int
    | Closure_representation of
        Value_slot.t Unboxed_fields.t
        * Function_slot.t Function_slot.Map.t
        * Function_slot.t

  val ids_for_export : t -> Ids_for_export.t

  val apply_renaming : t -> Renaming.t -> t
end

type param_decision =
  | Keep of Variable.t * Flambda_kind.With_subkind.t
  | Delete
  | Unbox of Variable.t Unboxed_fields.t

val arity_of_decisions : param_decision list -> [`Complex] Flambda_arity.t

type my_closure_param_decision =
  | Keep_my_closure
  | Unbox_my_closure of Variable.t Unboxed_fields.t

val print_param_decision : Format.formatter -> param_decision -> unit

type result =
  { db : Datalog.database;
    unboxed_fields : unboxed Code_id_or_name.Map.t;
    changed_representation :
      (Changed_representation.t * Code_id_or_name.t) Code_id_or_name.Map.t
  }

type calling_convention_change =
  | Not_changing_calling_convention of
      { used_params : Points_to_analysis.keep_or_delete list;
        never_returns : bool
      }
  | Changing_calling_convention of
      { my_closure_decision : my_closure_param_decision;
        params_decisions : param_decision list;
        return_decisions : param_decision list;
        never_returns : bool
      }

module Code_changes : sig
  type t

  val ids_for_export : t -> Ids_for_export.t

  val apply_renaming : t -> Renaming.t -> t
end

val get_calling_convention_change :
  Code_changes.t ->
  analysis_scope:Analysis_scope.t ->
  params_arity:[`Complex] Flambda_arity.t ->
  Code_id.t ->
  calling_convention_change

val is_changing_calling_convention :
  Code_changes.t -> analysis_scope:Analysis_scope.t -> Code_id.t -> bool

(* Returns [None] for code ids of units that did not participate in the
   solve. *)
val find_code_metadata :
  Code_changes.t ->
  analysis_scope:Analysis_scope.t ->
  Code_id.t ->
  Code_metadata.t option

(* Can only be called for code ids which participated in the solve. *)
val get_original_params_arity :
  Code_changes.t ->
  analysis_scope:Analysis_scope.t ->
  Code_id.t ->
  [`Complex] Flambda_arity.t

(* Can only be called for code ids which participated in the solve. *)
val get_original_result_arity :
  Code_changes.t ->
  analysis_scope:Analysis_scope.t ->
  Code_id.t ->
  [`Complex] Flambda_arity.t

val pp_result : Format.formatter -> result -> unit

(** The code changes of the given code ids, for those which have some. *)
val restrict_code_changes : Code_changes.t -> Code_id.Set.t -> Code_changes.t

val perform_analysis :
  ?stats:Datalog.Schedule.stats ->
  Datalog.database ->
  analysis_scope:Analysis_scope.t ->
  result

val compute_code_changes :
  result ->
  analysis_scope:Analysis_scope.t ->
  rewrite_kind_with_subkind:
    (Name.t -> Flambda_kind.With_subkind.t -> Flambda_kind.With_subkind.t) ->
  rewrite_result_types:
    (my_closure:Variable.t ->
    params:(Variable.t * Points_to_analysis.keep_or_delete) list ->
    results:(Variable.t * Points_to_analysis.keep_or_delete) list ->
    Result_types.t ->
    Result_types.t Or_unknown_or_bottom.t) ->
  code_deps:Traverse_acc.Code_dep.t Code_id.Map.t ->
  Code_changes.t

val rewrite_code_age_relation :
  Code_changes.t -> Code_age_relation.t -> Code_age_relation.t
