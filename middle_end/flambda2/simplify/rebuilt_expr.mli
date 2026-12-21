(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                   Mark Shinwell, Jane Street Europe                    *)
(*                                                                        *)
(*   Copyright 2021 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* CR mshinwell: This module is also convenient for building terms outside the
   simplifier: [from_lcnf] uses it, as does [Fexpr_to_flambda]. It should be
   moved into a shared place. *)

(** The type of expressions constructed by the simplifier.

    Using a type that is different from [Expr.t] enables us to robustly avoid
    rebuilding terms during simplification when unnecessary, e.g. during
    speculative inlining tests.

    Note that this module relies on the [UA.t] values passed in to determine the
    semantics of values of type [t]. As such, values of type [t] must not be
    passed between contexts where the value of [UA.do_not_rebuild_terms]
    differs. *)

open! Flambda

type t

type rebuilt_expr = t

val print : Are_rebuilding_terms.t -> Format.formatter -> t -> unit

(** This function may only be used when rebuilding terms. *)
val to_expr : t -> Are_rebuilding_terms.t -> Expr.t

val to_apply_cont : t -> Apply_cont.t option

val is_cold : t -> bool

val mark_as_cold : t -> t

val can_be_removed_as_invalid : t -> Are_rebuilding_terms.t -> bool

val cost_metrics : t -> Cost_metrics.t

val free_names : t -> Name_occurrences.t

val notify_removed : operation:Removed_operations.t -> t -> t

(** This should only be used by [Expr_builder] to make sure occurrences of
    function slots and value slots are recorded. *)
val create_let :
  Are_rebuilding_terms.t ->
  Bound_pattern.t ->
  Named.t Or_null.t (* must not be [Null] if we are rebuilding terms *) ->
  body:t ->
  free_names_of_defining_expr:Name_occurrences.t ->
  cost_metrics_of_defining_expr:Cost_metrics.t ->
  t

val create_apply : Are_rebuilding_terms.t -> is_cold:bool -> Apply.t -> t

(** [Apply_cont] expressions are always rebuilt to allow optimisations in
    [Simplify_switch_expr] and [Simplify_let_cont_expr]. *)
val create_apply_cont : is_cold:bool -> Apply_cont.t -> t

module Function_params_and_body : sig
  type t

  val create :
    return_continuation:Continuation.t ->
    exn_continuation:Continuation.t ->
    Bound_parameters.t ->
    body:rebuilt_expr ->
    my_closure:Variable.t ->
    my_alloc_mode:Alloc_mode.For_applications.t ->
    my_depth:Variable.t ->
    t

  (** This function may only be used when rebuilding terms. *)
  val to_function_params_and_body :
    t -> Are_rebuilding_terms.t -> Function_params_and_body.t

  val cost_metrics : t -> Cost_metrics.t

  val free_names : t -> Name_occurrences.t

  val recursive : t -> Recursive.t

  val is_my_closure_used : t -> bool
end

module Continuation_handler : sig
  type t

  val create :
    Bound_parameters.t -> handler:rebuilt_expr -> is_exn_handler:bool -> t

  val arity : t -> [> ] Flambda_arity.t

  val is_zero_arity_handler : t -> rebuilt_expr option

  val cost_metrics_of_handler : t -> Cost_metrics.t

  val free_names_of_handler : t -> Name_occurrences.t

  val free_names : t -> Name_occurrences.t
end

val create_non_recursive_let_cont :
  Are_rebuilding_terms.t ->
  Continuation.t ->
  Continuation_handler.t ->
  body:t ->
  t

val create_non_recursive_let_cont' :
  Are_rebuilding_terms.t ->
  Continuation.t ->
  Continuation_handler.t ->
  body:t ->
  num_free_occurrences_of_cont_in_body:Num_occurrences.t ->
  is_applied_with_traps:bool ->
  t

val create_recursive_let_cont :
  Are_rebuilding_terms.t ->
  invariant_params:Bound_parameters.t ->
  Continuation_handler.t Continuation.Lmap.t ->
  body:t ->
  t

val create_switch : Are_rebuilding_terms.t -> is_cold:bool -> Switch_expr.t -> t

val create_invalid : Invalid.t -> t

val bind_no_simplification :
  Are_rebuilding_terms.t ->
  bindings:(Bound_var.t * Code_size.t * Named.t) list ->
  body:t ->
  t

(** Binds the pattern to the result of the defining expression, as [create_let]
    does. The free names and the cost metrics of the defining expression are
    computed from it. The code of the functions of a set of closures is counted
    as having size zero. This function is for building terms outside the
    simplifier. *)
val create_let_of_named :
  Are_rebuilding_terms.t ->
  machine_width:Target_system.Machine_width.t ->
  Bound_pattern.t ->
  Named.t ->
  body:t ->
  t

module Unique_continuation_handlers : sig
  (* Uses the parameters and handler expression to avoid re-opening the name
     abstraction *)

  type 'a t

  val empty : 'a t

  val add :
    Are_rebuilding_terms.t ->
    Bound_parameters.t ->
    rebuilt_expr ->
    is_exn_handler:bool ->
    free_names_without_params:Name_occurrences.t ->
    'a ->
    'a t ->
    'a t

  val find_opt :
    Are_rebuilding_terms.t ->
    Bound_parameters.t ->
    rebuilt_expr ->
    is_exn_handler:bool ->
    free_names_without_params:Name_occurrences.t ->
    'a t ->
    ('a * Simple.t list) option
end
