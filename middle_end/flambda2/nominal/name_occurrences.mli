(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2019 OCamlPro SAS                                          *)
(*   Copyright 2019 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** A structure for counting name-like entities that occur free in terms or
    types. *)

(* CR mshinwell: (from gbury on PR#44) Additionally, it might be useful in the
   future to extend the Name_occurrences.t type to distinguish names used one
   semantically from those used once syntaxically, so that variables used once,
   but in the body of a loop can be distinguished from those that are really
   only used once in a program. *)

type t

val empty : t

val is_empty : t -> bool

val print : Format.formatter -> t -> unit

val equal : t -> t -> bool

val apply_renaming : t -> Renaming.t -> t

include Contains_ids.S with type t := t

(** True if and only if [not (equal (apply_renaming t renaming) t)] *)
val affected_by_renaming : t -> Renaming.t -> bool

val singleton_continuation : Continuation.t -> t

val singleton_continuation_in_trap_action : Continuation.t -> t

val add_continuation : t -> Continuation.t -> has_traps:bool -> t

val count_continuation : t -> Continuation.t -> Num_occurrences.t

val continuation_is_applied_with_traps : t -> Continuation.t -> bool

val count_variable : t -> Variable.t -> Num_occurrences.t

val count_variable_normal_mode : t -> Variable.t -> Num_occurrences.t

val count_variable_by_name_mode :
  t -> Variable.t -> Num_occurrences.By_name_mode.t

(** [Num_occurrences.By_name_mode.needed_by_phantom_let] applied to the
    occurrence counts of the variable in [t]. *)
val variable_needed_by_phantom_let : t -> Variable.t -> bool

val singleton_variable : Variable.t -> Name_mode.t -> t

val add_variable : t -> Variable.t -> Name_mode.t -> t

val add_symbol : t -> Symbol.t -> Name_mode.t -> t

val add_name : t -> Name.t -> Name_mode.t -> t

val add_function_slot_in_projection : t -> Function_slot.t -> Name_mode.t -> t

val add_value_slot_in_projection : t -> Value_slot.t -> Name_mode.t -> t

val add_function_slot_in_declaration : t -> Function_slot.t -> Name_mode.t -> t

val add_value_slot_in_declaration : t -> Value_slot.t -> Name_mode.t -> t

(** Closure_variables and function slots in types count as both projection and
    declaration *)
val add_function_slot_in_types : t -> Function_slot.t -> t

val add_value_slot_in_types : t -> Value_slot.t -> t

val singleton_code_id : Code_id.t -> Name_mode.t -> t

(** If the use of the code ID is in a "newer version of" field, use
    [add_newer_version_of_code_id], not this function -- see below. *)
val add_code_id : t -> Code_id.t -> Name_mode.t -> t

(** [add_newer_version_of_code_id] registers a use of a code ID occurring in a
    "newer version of" field (e.g. in [Flambda_static.Static_part.code]). *)
val add_newer_version_of_code_id : t -> Code_id.t -> Name_mode.t -> t

val singleton_name : Name.t -> Name_mode.t -> t

val singleton_symbol : Symbol.t -> Name_mode.t -> t

val create_variables : Variable.Set.t -> Name_mode.t -> t

val create_names : Name.Set.t -> Name_mode.t -> t

(* val create_value_slots : Value_slot.Set.t -> t *)

(** [diff t1 ~without:t2] removes from [t1] all those names that occur in [t2].

    The number of occurrences of any names in the return value will be exactly
    the same as in [t1].

    Note that a code ID in [t2] will not only be removed from the code ID set in
    [t1] but also the newer-version-of code ID set in [t1]. *)
val diff : t -> without:t -> t

val union : t -> t -> t

val union_list : t list -> t

val no_free_names : 'a -> t

val free_names_set :
  fold:(('key -> t -> t) -> 'set -> t -> t) ->
  add_key:(t -> 'key -> t) ->
  'set ->
  t

val free_names_map :
  fold:(('key -> 'value -> t -> t) -> 'map -> t -> t) ->
  add_key:(t -> 'key -> t) ->
  free_names_value:('value -> t) ->
  'map ->
  t

val free_names_code_id_set : Code_id.Set.t -> Name_mode.t -> t

val free_names_name_map : ('a -> t) -> 'a Name.Map.t -> Name_mode.t -> t

(** [subset_domain t1 t2] is the usual "set subset" test on the names occurring
    in [t1] and [t2]. The numbers of occurrences and the name_modes of those
    occurrences are ignored. *)
val subset_domain : t -> t -> bool

val inter_domain_is_non_empty : t -> t -> bool

val no_variables : t -> bool

val no_continuations : t -> bool

val continuations : t -> Continuation.Set.t

val continuations_with_traps : t -> Continuation.Set.t

val continuations_including_in_trap_actions : t -> Continuation.Set.t

val function_slots_in_normal_projections : t -> Function_slot.Set.t

val all_function_slots_at_normal_mode : t -> Function_slot.Set.t

val value_slots_in_normal_projections : t -> Value_slot.Set.t

val all_value_slots_at_normal_mode : t -> Value_slot.Set.t

val symbols : t -> Symbol.Set.t

val code_ids : t -> Code_id.Set.t

val newer_version_of_code_ids : t -> Code_id.Set.t

val restrict_to_value_slots_and_function_slots : t -> t

val code_ids_and_newer_version_of_code_ids : t -> Code_id.Set.t

val without_code_ids : t -> t

val with_only_variables : t -> t

val with_only_names : t -> t

(** The value returned by this function only records occurrences in two fields:

    - names, as per the input

    - code IDs, containing *both* the code IDs and the "newer version of" code
      IDs from the input.

    The "newer version of" code IDs field in the returned value will always be
    empty. *)
val with_only_names_and_code_ids_promoting_newer_version_of : t -> t

val without_names_or_continuations : t -> t

val mem_var : t -> Variable.t -> bool

val mem_symbol : t -> Symbol.t -> bool

val mem_name : t -> Name.t -> bool

val mem_code_id : t -> Code_id.t -> bool

val mem_continuation : t -> Continuation.t -> bool

val value_slot_is_used_or_imported : t -> Value_slot.t -> bool

val remove_var : t -> var:Variable.t -> t

val remove_var_opt : t -> var:Variable.t option -> t

val remove_code_id_or_symbol : t -> code_id_or_symbol:Code_id_or_symbol.t -> t

val remove_continuation : t -> continuation:Continuation.t -> t

val greatest_name_mode_var : t -> Variable.t -> Name_mode.Or_absent.t

val downgrade_occurrences_at_strictly_greater_name_mode : t -> Name_mode.t -> t

(** The occurrences of a single name, by name mode. *)
module Occurrences_of_one_name : sig
  type t

  val none : t

  val equal : t -> t -> bool

  val one_normal_occurrence : t

  val union : t -> t -> t

  (** As for [increase_counts], below. *)
  val increase_count : t -> t

  val remove_one_normal_occurrence : t -> t

  val by_name_mode : t -> Num_occurrences.By_name_mode.t

  (** The total number of occurrences, whatever their name mode. *)
  val num_occurrences : t -> Num_occurrences.t
end

val fold_variables_with_occurrences :
  t -> init:'a -> f:('a -> Variable.t -> Occurrences_of_one_name.t -> 'a) -> 'a

val add_occurrences_of_variable :
  t -> Variable.t -> Occurrences_of_one_name.t -> t

(** The ways in which a continuation can occur. An application with traps is
    recorded both as [Applied] and as [Applied_with_traps]. *)
type continuation_use =
  | Applied
  | Applied_with_traps
  | In_trap_action

val fold_continuations_with_occurrences :
  t ->
  init:'a ->
  f:
    ('a ->
    Continuation.t ->
    continuation_use ->
    Occurrences_of_one_name.t ->
    'a) ->
  'a

val add_occurrences_of_continuation :
  t -> Continuation.t -> continuation_use -> Occurrences_of_one_name.t -> t

(** The given free names without any variables, continuations or slots (symbols
    are kept). *)
val without_variables_continuations_or_slots : t -> t

(** Whether any function slot or value slot occurs, in a projection or in a
    declaration. *)
val has_slots : t -> bool

(** [union_slots t ~slots_of] adds to [t] the occurrences of slots, and only
    those, in [slots_of]. *)
val union_slots : t -> slots_of:t -> t

(** Like [increase_counts], but only for the slots. *)
val increase_counts_of_slots : t -> t

val fold_names : t -> init:'a -> f:('a -> Name.t -> 'a) -> 'a

val fold_variables : t -> init:'a -> f:('a -> Variable.t -> 'a) -> 'a

val fold_continuations_including_in_trap_actions :
  t -> init:'a -> f:('a -> Continuation.t -> 'a) -> 'a

val fold_code_ids : t -> init:'a -> f:('a -> Code_id.t -> 'a) -> 'a

val increase_counts : t -> t
