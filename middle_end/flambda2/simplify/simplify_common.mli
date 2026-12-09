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

(** Miscellaneous utility functions and types used by the simplifier. *)

open! Flambda

(** There are two (nested, higher-order) levels of continuations here:

    - one of them, the "term-level continuation" expresses the traversal order
      (enabling values to be held in the closures corresponding to meta-level
      continuations until they are needed later);

    - the other, the "compiler-level continuation" ensures that the simplifier
      is tail recursive.

    In the future the first continuation might be removed by
    defunctionalisation. *)

(** [rebuild] and [after_rebuild] form the compiler-level continuation. *)

type after_rebuild =
  Rebuilt_expr.t -> Upwards_acc.t -> Rebuilt_expr.t * Upwards_acc.t

type 'a rebuild =
  'a ->
  Upwards_acc.t ->
  after_rebuild:after_rebuild ->
  Rebuilt_expr.t * Upwards_acc.t

(** [down_to_up] is the term-level continuation.

    Calling [down_to_up] doesn't mean that the downwards pass has been
    completely finished and we are ready to start the upwards pass. It means
    that the downwards pass has reached the end of some subexpression, at which
    point another subexpression can be traversed downwards, or (after all such
    subexpressions have been traversed) the upwards pass may begin. *)
type 'a down_to_up =
  Downwards_acc.t -> 'a -> Simplified_expr.t * Downwards_acc.t

(** The environments and accumulators for simplification are as follows:

    - [Downwards_env], which operates like a normal typing environment following
      the scope of terms. It is discarded when the end of a given subexpression
      (a "terminator" expression, such as an [Apply]) is reached, upon which
      point the current [down_to_up] is called;

    - [Downwards_acc], which contains [Downwards_env] in addition to extra
      information (not scope-based) that is accumulated across all
      subexpressions;

    - [Upwards_env], which operates like a normal environment for the upwards
      pass, mainly used to record the handler expressions of continuations. It
      is discarded when the end of a given subexpression is reached.

    - [Upwards_acc], which contains [Upwards_env] in addition to extra
      information that is accumulated across all subexpressions.

    Upon changing from the downwards to the upwards pass, some information is
    propagated from the [Downwards_acc] to the [Upwards_acc]. (In fact the
    [Upwards_acc] contains the [Downwards_acc] from which it was created.) *)
type 'a expr_simplifier =
  Downwards_acc.t ->
  'a ->
  down_to_up:Simplified_expr.t down_to_up ->
  Simplified_expr.t * Downwards_acc.t

type simplify_toplevel =
  Downwards_acc.t ->
  Expr.t ->
  return_continuation:Continuation.t ->
  return_arity:[`Complex] Flambda_arity.t ->
  exn_continuation:Continuation.t ->
  Rebuilt_expr.t * Upwards_acc.t

type simplify_function_body =
  Downwards_acc.t ->
  Expr.t ->
  return_continuation:Continuation.t ->
  return_arity:[`Complex] Flambda_arity.t ->
  exn_continuation:Continuation.t ->
  loopify_state:Loopify_state.t ->
  params:Bound_parameters.t ->
  implicit_params:Bound_parameters.t ->
  Rebuilt_expr.t * Upwards_acc.t

val simplify_projection :
  Downwards_acc.t ->
  original_term:Named.t ->
  deconstructing:Flambda2_types.t ->
  shape:Flambda2_types.t ->
  result_var:Bound_var.t ->
  result_kind:Flambda_kind.t ->
  Simplify_primitive_result.t

val update_exn_continuation_extra_args :
  Upwards_acc.t ->
  exn_cont_use_id:Apply_cont_rewrite_id.t ->
  Apply_expr.t ->
  Apply_expr.t

(** Create a projection from a tuple (assumed to be a [size]-tuple of OCaml
    values). *)
val project_tuple :
  machine_width:Target_system.Machine_width.t ->
  dbg:Debuginfo.t ->
  size:int ->
  field:int ->
  Simple.t ->
  Named.t

(** Split a direct over-application into a full application followed by the
    application of the leftover arguments. *)
val split_direct_over_application :
  Apply_expr.t ->
  callee's_code_id:Code_id.t ->
  callee's_code_metadata:Code_metadata.t ->
  Expr.t

type apply_cont_context =
  | Apply_cont_expr
  | Switch_branch

val apply_cont_use_kind :
  context:apply_cont_context -> Apply_cont.t -> Continuation_use_kind.t

val clear_demoted_trap_action_and_patch_unused_exn_bucket :
  Upwards_acc.t -> Apply_cont.t -> Apply_cont.t

(** The array kind, made as precise as the type of the array allows. An array of
    values is specialized to the values that are both of the class of the array
    kind and of the class that the type gives the elements, if the GC can ignore
    them. The result is [Bottom] if the type shows that the array has no element
    of the array kind.

    Warning: This function relies on [T.meet_is_array_of_values] and
    [T.meet_is_non_empty_naked_number_array], which are only right for an array
    that has an element. So this function is only safe for operations that are
    invalid on empty arrays. *)
val specialise_array_kind :
  Downwards_acc.t ->
  Flambda_primitive.Array_kind.t ->
  array_ty:Flambda2_types.t ->
  Flambda_primitive.Array_kind.t Or_bottom.t

(** The class of an array load or of an array set, specialized to an array kind
    that [specialise_array_kind] returned. The result is [Bottom] if the array
    may hold no value of the class, so this function too is only safe for
    operations that are invalid on empty arrays. Otherwise it is the values of
    the class that the array may hold if the GC can ignore them, and the class
    unchanged if not, or if the array kind is not that of an array of values. *)
val narrow_array_element_class :
  Flambda_primitive.Array_kind.t ->
  Scannable.Class.t ->
  Scannable.Class.t Or_bottom.t

(** The kind of the elements that an array holds when it is made, by a
    [Make_array] or as the copy of a [Duplicate_array], for an array kind whose
    elements have kind [element_kind]. Null is added to every class of values in
    which some value is not a tagged integer: not to the class of tagged
    integers, nor to the class that no value is in. This keeps what Simplify
    knew of such an array before an array kind had a class: only the elements of
    an array of tagged integers were known not to be null, and a [Make_array] of
    tagged integers with a null element was invalid. *)
val element_kind_of_made_array :
  Flambda_kind.With_subkind.t -> Flambda_kind.With_subkind.t

(** General notes about symbol projections (applicable to [Block_load] and
    [Project_value_slot] primitives):

    Projections from symbols bound to variables are important to remember, since
    if such a variable occurs in a set of closures environment or other value
    that can potentially be lifted, the knowledge that the variable is equal to
    a symbol projection can make the difference between being able to lift and
    not being able to lift. We try to avoid recording symbol projections whose
    answer is known (in particular the answer is a symbol or a constant), since
    such symbol projection knowledge doesn't affect lifting decisions.

    We only need to record a projection if the defining expression remains as a
    [Prim]. In particular if the defining expression simplified to a variable
    (via the [Simple] constructor), then in the event that the variable is
    itself a symbol projection, the environment will already know this fact.

    We don't need to record a projection if we are currently at toplevel, since
    any variable involved in a constant to be lifted from that position will
    also be at toplevel. *)
val add_symbol_projection :
  Downwards_acc.t ->
  projected_from:Simple.t ->
  Symbol_projection.Projection.t ->
  projection_bound_to:Bound_var.t ->
  kind:Flambda_kind.With_subkind.t ->
  Downwards_acc.t

val place_required_lifted_constants :
  bound_names:Name_occurrences.t ->
  Rebuilt_expr.t ->
  Upwards_acc.t ->
  Rebuilt_expr.t * Upwards_acc.t

(** Place all remaining lifted constants in the accumulator around the given
    expression. Used at the end of simplification to ensure all lifted constants
    are placed. *)
val place_all_remaining_lifted_constants :
  Rebuilt_expr.t -> Upwards_acc.t -> Rebuilt_expr.t * Upwards_acc.t
