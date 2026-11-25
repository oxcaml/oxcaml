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

open! Flambda.Import

type resolver =
  Compilation_unit.t -> Flambda2_types.Typing_env.Serializable.t option

type get_imported_code = unit -> Exported_code.t

type t

(** Print a human-readable version of the given environment. *)
val print : Format.formatter -> t -> unit

(** Create a new environment, marked as being at the toplevel of a compilation
    unit. *)
val create :
  ppf_dump:Format.formatter ->
  round:int ->
  machine_width:Target_system.Machine_width.t ->
  resolver:resolver ->
  get_imported_code:get_imported_code ->
  propagating_float_consts:bool ->
  unit_toplevel_exn_continuation:Continuation.t ->
  unit_toplevel_return_continuation:Continuation.t ->
  toplevel_my_alloc_region:Variable.t ->
  t

val ppf_dump : t -> Format.formatter

val all_code : t -> Code.t Code_id.Map.t

val machine_width : t -> Target_system.Machine_width.t

val resolver :
  t -> Compilation_unit.t -> Flambda2_types.Typing_env.Serializable.t option

val propagating_float_consts : t -> bool

val at_unit_toplevel : t -> bool

val set_at_unit_toplevel_state : t -> bool -> t

val is_defined_at_toplevel : t -> Variable.t -> bool

val add_symbol_projection : t -> Variable.t -> Symbol_projection.t -> t

val find_symbol_projection : t -> Variable.t -> Symbol_projection.t option

val unit_toplevel_return_continuation : t -> Continuation.t

val unit_toplevel_exn_continuation : t -> Continuation.t

val unit_toplevel_alloc_region : t -> Variable.t

val increment_continuation_scope : t -> t

val bump_current_level_scope : t -> t

val get_continuation_scope : t -> Scope.t

val typing_env : t -> Flambda2_types.Typing_env.t

val define_continuations : can_be_lifted:bool -> t -> Continuation.t list -> t

val define_variable : t -> Bound_var.t -> Flambda_kind.t -> t

val define_extra_variable : t -> Bound_var.t -> Flambda_kind.t -> t

val add_name : t -> Bound_name.t -> Flambda2_types.t -> t

val add_variable : t -> Bound_var.t -> Flambda2_types.t -> t

val add_equation_on_variable : t -> Variable.t -> Flambda2_types.t -> t

val mem_variable : t -> Variable.t -> bool

val add_symbol : t -> Symbol.t -> Flambda2_types.t -> t

val define_symbol : t -> Symbol.t -> Flambda_kind.t -> t

val mem_symbol : t -> Symbol.t -> bool

val find_symbol : t -> Symbol.t -> Flambda2_types.t

val add_equation_on_symbol : t -> Symbol.t -> Flambda2_types.t -> t

val define_name : t -> Bound_name.t -> Flambda_kind.t -> t

val define_name_if_undefined : t -> Bound_name.t -> Flambda_kind.t -> t

val add_equation_on_name : t -> Name.t -> Flambda2_types.t -> t

val define_parameters : extra:bool -> t -> params:Bound_parameters.t -> t

val add_parameters :
  extra:bool ->
  ?name_mode:Name_mode.t ->
  t ->
  Bound_parameters.t ->
  param_types:Flambda2_types.t list ->
  t

val add_parameters_with_unknown_types :
  extra:bool ->
  ?alloc_modes:Alloc_mode.For_types.t list ->
  ?name_mode:Name_mode.t ->
  t ->
  Bound_parameters.t ->
  t

val mark_parameters_as_toplevel : t -> Bound_parameters.t -> t

val extend_typing_environment :
  t -> Flambda2_types.Typing_env_extension.With_extra_variables.t -> t

val with_typing_env : t -> Flambda2_types.Typing_env.t -> t

val map_typing_env :
  t -> f:(Flambda2_types.Typing_env.t -> Flambda2_types.Typing_env.t) -> t

val check_simple_is_bound : t -> Simple.t -> unit

val define_code : t -> code_id:Code_id.t -> code:Code.t -> t

val mem_code : t -> Code_id.t -> bool

(** This function raises if the code ID is unbound. *)
val find_code_exn : t -> Code_id.t -> Code_or_metadata.t

(** This function raises if the code ID is unbound. *)
val find_code_metadata_exn : t -> Code_id.t -> Code_metadata.t

val set_inlined_debuginfo : t -> from:t -> t

(** For simplifying terms whose debuginfo is already in the current inlining
    context. *)
val clear_inlined_debuginfo : t -> t

val merge_inlined_debuginfo_and_forward_inlined_attribute :
  t ->
  from_apply_expr:Inlined_debuginfo.t ->
  inlined_attribute:Inlined_attribute.t ->
  t

val add_inlined_debuginfo : t -> Debuginfo.t -> Debuginfo.t

val round : t -> int

val set_inlining_state : t -> Inlining_state.t -> t

val get_inlining_state : t -> Inlining_state.t

val add_cse :
  t ->
  Flambda_primitive.Eligible_for_cse.t ->
  bound_to:Simple.t ->
  name_mode:Name_mode.t ->
  t

val find_cse : t -> Flambda_primitive.Eligible_for_cse.t -> Simple.t option

val find_comparison_result : t -> Variable.t -> Comparison_result.t option

val cse : t -> Common_subexpression_elimination.t

val comparison_results : t -> Comparison_result.t Variable.Map.t

val with_cse : t -> Common_subexpression_elimination.t -> t

module Disable_inlining_reason : sig
  type t =
    | Stub
    | Speculative_inlining
end

val set_do_not_rebuild_terms_and_disable_inlining :
  t -> Disable_inlining_reason.t -> t

val set_disable_inlining : t -> Disable_inlining_reason.t -> t

module Disable_inlining : sig
  type t =
    | Disable_inlining of Disable_inlining_reason.t
    | Do_not_disable_inlining
end

val disable_inlining : t -> Disable_inlining.t

val disable_partial_application_stub_generation : t -> bool

(** This is the [@inlined] attribute (after forwarding) that was provided on the
    [apply] to the innermost inlined function we are currently simplifying, and
    the value that should be used for [@inlined forward] calls within.

    It is [None] if we are not currently inside an inlined body. *)
val inlined_attribute_to_forward :
  t -> (Inlined_attribute.t * forwarded_from:Inlined_debuginfo.t) option

val enter_set_of_closures : t -> t

val enter_stub_function : t -> t

val set_rebuild_terms : t -> t

val are_rebuilding_terms : t -> Are_rebuilding_terms.t

val enter_closure :
  Code_id.t ->
  return_continuation:Continuation.t ->
  exn_continuation:Continuation.t ->
  my_closure:Variable.t ->
  my_alloc_region:Variable.t ->
  t ->
  t

val closure_info : t -> Closure_info.t

val inlining_arguments : t -> Inlining_arguments.t

val set_inlining_arguments : Inlining_arguments.t -> t -> t

val enter_inlined_apply :
  called_code:Code.t -> apply:Apply.t -> was_inline_always:bool -> t -> t

val generate_phantom_lets : t -> bool

val inlining_history_tracker : t -> Inlining_history.Tracker.t

val set_inlining_history_tracker : Inlining_history.Tracker.t -> t -> t

val relative_history : t -> Inlining_history.Relative.t

val loopify_state : t -> Loopify_state.t

val set_loopify_state : Loopify_state.t -> t -> t

val with_code_age_relation : Code_age_relation.t -> t -> t

val enter_set_of_handlers :
  t ->
  lifted_free_vars:Lifted_free_var.t list ->
  lifted_params:Bound_parameters.t ->
  t

val add_lifted_constant_state :
  ?maybe_already_defined:unit -> t -> Lifted_constant_state.t -> t

(** {2 Continuation lifting analysis}

    The following functions track information about the current continuation. *)

(** The variables defined in normal mode by the current continuation handler
    (including its parameters), in the order of their definition. This is
    exactly the free variables that would become lifted parameters if we decide
    to lift a continuation out of the current one. *)
val variables_defined_in_current_continuation : t -> Lifted_free_var.t list

(** The variables defined by the current continuation handler that cannot be
    used in normal mode (phantom variables), in the order of their definition.
    They are bound as optimised out in the handler of a continuation lifted out
    of the current one. *)
val phantom_variables_defined_in_current_continuation : t -> Bound_var.t list

(** Record a liftable let cont seen in the current environment, increasing the
    lifting cost accordingly. *)
val add_liftable_let_cont : t -> t

(** The cost is the total number of lifted params that specialization would
    create. *)
val cost_of_lifting_continuations_out_of_current_one : t -> int

(** {2 Lifted continuations}

    The lifted continuations are the continuations currently in scope that have
    been lifted out of a specialized handler. The handler for a lifted
    continuation has extra parameters for the free variables in the scope it was
    originally defined in, and their uses need to be rewritten to add additional
    arguments representing those lifted free variables. *)

(** Record that a continuation has been lifted, with its free variables: its
    uses in the scope of this environment will pass the corresponding arguments,
    before the other arguments (after them for an exception handler). *)
val add_lifted_continuation :
  t ->
  Continuation.t ->
  free_vars:Lifted_free_var.t list ->
  is_exn_handler:bool ->
  t

val inherit_lifted_continuations : from:t -> t -> t

(** In a replayed (specialized) handler, bind the free variables of the given
    lifted continuation to the corresponding variables in the current pass. *)
val bind_lifted_free_vars_in_replay : t -> Continuation.t -> t

val has_lifted_params : t -> Continuation.t -> bool

val add_lifted_args_to_apply_cont : t -> Apply_cont.t -> Apply_cont.t

val add_lifted_args_to_exn_continuation :
  t -> Exn_continuation.t -> Exn_continuation.t

val must_inline : t -> bool

val replay_history : t -> Replay_history.t

val with_replay_history : (Replay_history.t * bool) option -> t -> t

val record_inlining_decision :
  apply:Apply_expr.t -> Call_site_inlining_decision_type.t -> t -> t

val with_join_analysis :
  Apply_cont_rewrite_id.t Join_analysis.t option -> t -> t

val join_analysis : t -> Apply_cont_rewrite_id.t Join_analysis.t option

val map_specialization_cost :
  f:(Specialization_cost.t -> Specialization_cost.t) -> t -> t

val specialization_cost : t -> Specialization_cost.t

val denv_for_lifted_continuation : denv_for_join:t -> denv:t -> t

val has_seen_a_non_liftable_continuation : t -> bool

val set_has_seen_a_non_liftable_continuation : t -> t

val is_cold : t -> bool

val mark_as_cold : t -> t
