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

(** What the rebuild needs to know about the solved analysis. *)
module Solution : sig
  type 'f t

  val ids_for_export : [`Without_types] t -> Ids_for_export.t

  val apply_renaming : [`Without_types] t -> Renaming.t -> [`Without_types] t
end

val solve_single : 'f Traverse.Problem.t -> 'f Solution.t

(** Combine the problems of the units of a whole program and solve them
    together.

    Returns, for each unit, the part of the solution that its rebuild needs: the
    data about its own identifiers, and about the symbols and code ids of other
    units that it mentions, and its symbols that other units mention. Querying
    the tables about another identifier is a fatal error. *)
val solve_whole_program :
  (Compilation_unit.t * [`Without_types] Traverse.Problem.t) list ->
  (Compilation_unit.t * [`Without_types] Solution.t) list

val get_unboxed_fields :
  'f Solution.t -> Code_id_or_name.t -> Unboxing_analysis.unboxed option

val get_changed_representation :
  'f Solution.t ->
  Code_id_or_name.t ->
  Unboxing_analysis.Changed_representation.t option

type decision =
  | Keep
  | Delete
  | Unbox of Unboxing_analysis.unboxed

val get_decision : 'f Solution.t -> Name.t -> decision

val code_id_has_use : 'f Solution.t -> Code_id.t -> bool

val has_source : 'f Solution.t -> Code_id_or_name.t -> bool

val field_used : 'f Solution.t -> Code_id_or_name.t -> Field.t -> bool

(* The call queries below expect the corresponding application to have been
   recorded during traversal. *)
val code_id_actually_directly_called :
  'f Solution.t ->
  Name.t ->
  original_params_arity:[`Complex] Flambda_arity.t ->
  original_result_arity:[`Complex] Flambda_arity.t ->
  Code_id.Set.t Or_unknown.t

val arguments_used_by_known_arity_call :
  'f Solution.t ->
  Code_id_or_name.t ->
  params_arity:[`Complex] Flambda_arity.t ->
  return_arity:[`Complex] Flambda_arity.t ->
  Points_to_analysis.keep_or_delete list * never_returns:bool

val arguments_used_by_unknown_arity_call :
  'f Solution.t ->
  Code_id_or_name.t ->
  params_arity:[`Complex] Flambda_arity.t ->
  return_arity:[`Complex] Flambda_arity.t ->
  Points_to_analysis.keep_or_delete list * never_returns:bool

val get_calling_convention_change :
  'f Solution.t ->
  params_arity:[`Complex] Flambda_arity.t ->
  Code_id.t ->
  Unboxing_analysis.calling_convention_change

val is_changing_calling_convention : 'f Solution.t -> Code_id.t -> bool

(* Returns [None] for code ids of units that did not participate in the
   solve. *)
val find_code_metadata : 'f Solution.t -> Code_id.t -> Code_metadata.t option

(** For a solution restricted to a unit, only the slots that the rebuilt unit
    may contain are included. *)
val slot_offsets : 'f Solution.t -> Slot_offsets.result

val rewrite_kind_with_subkind :
  'f Solution.t ->
  Name.t ->
  Flambda_kind.With_subkind.t ->
  Flambda_kind.With_subkind.t

val final_typing_env : 'f Solution.t -> ('f, typing_env) Traverse.With_types.t

(** The symbols of the unit that other units of a whole-program solve mention,
    which must remain global in the rebuilt unit. Empty for a single-unit
    solution. *)
val exported_symbols : 'f Solution.t -> Symbol.Set.t
