(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2021 OCamlPro SAS                                    *)
(*   Copyright 2014--2021 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

type t

val create :
  Symbol.t list ->
  Code_age_relation.t ->
  (Type_grammar.t * Binding_time.With_name_mode.t) Name.Map.t ->
  t

val defined_symbols_without_equations : t -> Symbol.t list

val code_age_relation : t -> Code_age_relation.t

val names_to_types :
  t -> (Type_grammar.t * Binding_time.With_name_mode.t) Name.Map.t

val create_from_closure_conversion_approx :
  machine_width:Target_system.Machine_width.t ->
  'a Value_approximation.t Symbol.Map.t ->
  t

val predefined_exceptions : Symbol.Set.t -> t

val free_function_slots_and_value_slots : t -> Name_occurrences.t

val print : Format.formatter -> t -> unit

val ids_for_export : t -> Ids_for_export.t

val apply_renaming : t -> Renaming.t -> t

val merge : t -> t -> t

val extract_symbol_approx :
  t -> Symbol.t -> (Code_id.t -> 'code) -> 'code Value_approximation.t

exception Binding_time_resolver_failure

val binding_time_resolver :
  (Compilation_unit.t -> t option) -> Name.t -> Binding_time.With_name_mode.t
