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

(** Environments and auxiliary structures used during closure conversion. *)

module IR : sig
  type simple =
    | Var of Ident.t
    | Const of Lambda.structured_constant

  type exn_continuation =
    { exn_handler : Continuation.t;
      extra_args :
        (simple * Flambda_debug_uid.t * Flambda_kind.With_subkind.t) list
    }

  type trap_action =
    | Push of { exn_handler : Continuation.t }
    | Pop of { exn_handler : Continuation.t }

  type user_visible =
    | User_visible
    | Not_user_visible

  type named =
    | Simple of simple
    | Get_tag of Ident.t (* Intermediary primitive for block switch *)
    | Begin_region of
        { ghost : bool;
          is_try_region : bool;
          parent_region : Ident.t option
        }
    | End_region of
        { is_try_region : bool;
          region : Ident.t;
          ghost : bool
        }
        (** [Begin_region] and [End_region] are needed because these primitives
            don't exist in Lambda *)
    | Prim of
        { prim : Lambda.primitive;
          args : simple list list;
          loc : Lambda.scoped_location;
          exn_continuation : exn_continuation option;
          region : Ident.t option;
          ghost_region : Ident.t option;
          alloc_region : Ident.t
        }

  type apply_kind =
    | Function
    | Method of
        { kind : Lambda.meth_kind;
          obj : simple
        }

  type apply =
    { kind : apply_kind;
      func : Ident.t;
      args : simple list;
      continuation : Continuation.t;
      exn_continuation : exn_continuation;
      loc : Lambda.scoped_location;
      region_close : Lambda.region_close;
      yielding : Lambda.yielding_kind;
      inlined : Lambda.inlined_attribute;
      probe : Lambda.probe;
      mode : Lambda.return_mode;
      region : Ident.t option;
      ghost_region : Ident.t option;
      alloc_region : Ident.t;
      args_arity : [`Complex] Flambda_arity.t;
      return_arity : [`Complex] Flambda_arity.t
    }

  type switch =
    { numconsts : int;
      (* CR mshinwell: use record types *)
      consts :
        (int * Continuation.t * Debuginfo.t * trap_action option * simple list)
        list;
      failaction :
        (Continuation.t * Debuginfo.t * trap_action option * simple list) option
    }

  val print_simple : Format.formatter -> simple -> unit

  val print_named : Format.formatter -> named -> unit
end

module Inlining : sig
  type inlinable_result =
    | Not_inlinable
    | Inlinable of Code.t

  val threshold : unit -> int

  val definition_inlining_decision :
    Inline_attribute.t ->
    Cost_metrics.t ->
    Function_decl_inlining_decision_type.t
end

(** Used to remember which [Variable.t] values correspond to which [Ident.t]
    values during closure conversion, and similarly for static exception
    identifiers. *)
module Env : sig
  type value_approximation = Code_or_metadata.t Value_approximation.t

  type t

  (** Create an environment marked as being at toplevel. *)
  val create : big_endian:bool -> t

  val set_not_at_toplevel : t -> t

  val at_toplevel : t -> bool

  val clear_local_bindings : t -> t

  val add_var : t -> Ident.t -> Variable.t -> Flambda_kind.With_subkind.t -> t

  val add_vars :
    t -> Ident.t list -> (Variable.t * Flambda_kind.With_subkind.t) list -> t

  val add_var_map :
    t -> (Variable.t * Flambda_kind.With_subkind.t) Ident.Map.t -> t

  val add_var_like :
    t ->
    Ident.t ->
    IR.user_visible ->
    Flambda_kind.With_subkind.t ->
    t * Variable.t

  val add_vars_like :
    t ->
    (Ident.t
    * Flambda_debug_uid.t
    * IR.user_visible
    * Flambda_kind.With_subkind.t)
    list ->
    t * Variable.t list

  val find_name : t -> Ident.t -> Name.t

  val find_name_exn : t -> Ident.t -> Name.t

  val find_var : t -> Ident.t -> Variable.t * Flambda_kind.With_subkind.t

  val find_var_exn : t -> Ident.t -> Variable.t * Flambda_kind.With_subkind.t

  val find_vars :
    t -> Ident.t list -> (Variable.t * Flambda_kind.With_subkind.t) list

  val add_global : t -> int -> Symbol.t -> t

  val find_global : t -> int -> Symbol.t

  val add_simple_to_substitute :
    t -> Ident.t -> Simple.t -> Flambda_kind.With_subkind.t -> t

  val add_simple_to_substitute_map :
    t -> (Simple.t * Flambda_kind.With_subkind.t) Ident.Map.t -> t

  val find_simple_to_substitute_exn :
    t -> Ident.t -> Simple.t * Flambda_kind.With_subkind.t

  val add_var_approximation : t -> Variable.t -> value_approximation -> t

  val add_block_approximation :
    t ->
    Variable.t ->
    Tag.Scannable.t ->
    Flambda_kind.Scannable_block_shape.t ->
    value_approximation array ->
    Alloc_mode.For_types.t ->
    t

  val find_var_approximation : t -> Variable.t -> value_approximation

  val current_depth : t -> Variable.t option

  val with_depth : t -> Variable.t -> t

  val current_unit : t -> Compilation_unit.t

  val big_endian : t -> bool

  val set_path_to_root : t -> Debuginfo.Scoped_location.t -> t

  val path_to_root : t -> Debuginfo.Scoped_location.t

  (* The inlining tracker is used to ensure that absolute histories are shared
     between functions defined under the same scope. *)
  val use_inlining_history_tracker : t -> Inlining_history.Tracker.t -> t

  val inlining_history_tracker : t -> Inlining_history.Tracker.t

  (* Relative paths are built directly from scoped locations.

     This is fine because when we convert a function call we know that it was
     never inlined beforehand and thus should inherit a path corresponding to
     its true location in the source file. *)
  val relative_history_from_scoped :
    loc:Debuginfo.Scoped_location.t -> t -> Inlining_history.Relative.t
end

(** Used to pipe some data through closure conversion *)
module Acc : sig
  type closure_info = private
    { code_id : Code_id.t;
      return_continuation : Continuation.t;
      exn_continuation : Exn_continuation.t;
      my_closure : Variable.t;
      is_purely_tailrec : bool;
      slot_offsets_at_definition : Slot_offsets.t
    }

  type t

  val create :
    cmx_loader:Flambda_cmx.loader ->
    machine_width:Target_system.Machine_width.t ->
    t

  val declared_symbols : t -> (Symbol.t * Static_const.t) list

  val lifted_sets_of_closures :
    t -> (Symbol.t Function_slot.Lmap.t * Flambda.Set_of_closures.t) list

  val shareable_constants : t -> Symbol.t Static_const.Map.t

  val code : t -> Code.t Code_id.Lmap.t

  val code_map : t -> Code.t Code_id.Map.t

  (** The free names of the expression being built, apart from its free
      variables and continuations, whose occurrences are tracked separately (see
      [num_occurrences_of_variable] and [num_occurrences_of_continuation]), and
      apart from the slots, which are only available for a whole function (see
      [leave_function_scope] and [free_names_with_slots]). *)
  val free_names : t -> Name_occurrences.t

  type function_scope

  (** To be called before starting to convert the body of a function. *)
  val enter_function_scope : t -> function_scope

  (** To be called once the body of a function has been converted: adds to the
      free names the occurrences of slots in that body, and returns to
      collecting the occurrences of slots for the enclosing function. *)
  val leave_function_scope : t -> function_scope -> t

  (** [free_names], together with the occurrences of slots collected so far for
      the function being converted. The slots occurring at toplevel are only
      collected in classic mode. *)
  val free_names_with_slots : t -> Name_occurrences.t

  val machine_width : t -> Target_system.Machine_width.t

  (** The inlining arguments for round zero, computed once from the command-line
      flags. *)
  val inlining_arguments : t -> Inlining_arguments.t

  val seen_a_function : t -> bool

  val with_seen_a_function : t -> bool -> t

  val add_declared_symbol : symbol:Symbol.t -> constant:Static_const.t -> t -> t

  val add_lifted_set_of_closures :
    symbols:Symbol.t Function_slot.Lmap.t ->
    set_of_closures:Flambda.Set_of_closures.t ->
    t ->
    t

  val add_shareable_constant :
    symbol:Symbol.t -> constant:Static_const.t -> t -> t

  val add_code :
    code_id:Code_id.t -> code:Code.t -> ?slot_offsets:Slot_offsets.t -> t -> t

  val add_free_names : Name_occurrences.t -> t -> t

  val add_free_names_of_prim_and_check_my_closure_use :
    Flambda_primitive.t -> t -> t

  (** Equivalent to [add_free_names_and_check_my_closure_use] on
      [Apply_expr.free_names_except_callee]. *)
  val add_free_names_of_apply_except_callee_and_check_my_closure_use :
    t -> Apply_expr.t -> t

  val add_free_names_of_apply_cont_and_check_my_closure_use :
    t ->
    Continuation.t ->
    args:Simple.t list ->
    trap_action:Trap_action.t option ->
    t

  val add_simple_to_free_names : t -> Simple.t -> t

  (** The number of occurrences of a variable in the expression being built.
      This is only meaningful until the binder of the variable is built. *)
  val num_occurrences_of_variable :
    t -> Variable.t -> Num_occurrences.By_name_mode.t

  val variable_is_used : t -> Variable.t -> bool

  (** To be called once the binder of a variable has been built. *)
  val leave_scope_of_variable : Variable.t -> t -> unit

  (** The number of applications of a continuation in the expression being
      built. This is only meaningful until the binder of the continuation is
      built. *)
  val num_occurrences_of_continuation : t -> Continuation.t -> Num_occurrences.t

  val continuation_is_applied_with_traps : t -> Continuation.t -> bool

  (** To be called when an expression that has been built, consisting solely of
      an application without trap action of the given continuation to the given
      variables, each of which occurs nowhere else, is discarded. *)
  val forget_goto : t -> Continuation.t -> args:Variable.t list -> unit

  (** [free_names], together with the occurrences of the given variables and
      continuations. *)
  val free_names_with_occurrences_of :
    t ->
    variables:Variable.t list ->
    continuations:Continuation.t list ->
    Name_occurrences.t

  (** Sets the free names to those of the body of a function that is being
      inlined, including the occurrences of its variables and continuations. *)
  val with_free_names_of_inlined_body : Name_occurrences.t -> t -> t

  (** Accounts for a variable that is free in the expression being built having
      been renamed. *)
  val rename_variable_in_free_names :
    t -> from:Variable.t -> to_:Variable.t -> unit

  val rename_continuation_in_free_names :
    t -> from:Continuation.t -> to_:Continuation.t -> unit

  type recursive_handlers_mark

  (** To be called before starting to build a set of recursive continuation
      handlers. *)
  val enter_recursive_handlers : t -> recursive_handlers_mark

  (** To be called once a set of recursive continuation handlers has been built:
      increases the numbers of occurrences of the variables and continuations
      used in the handlers that are bound outside of them, like
      [Name_occurrences.increase_counts]. *)
  val leave_recursive_handlers : t -> recursive_handlers_mark -> unit

  (** To be called once the binding of a continuation has been built: the
      occurrences of the continuation are forgotten, as is the information about
      its applications unless [keep_continuation_applications]. *)
  val leave_scope_of_continuation :
    Continuation.t -> keep_continuation_applications:bool -> t -> t

  val mark_continuation_as_untrackable : Continuation.t -> t -> t

  val continuation_known_arguments :
    cont:Continuation.t -> t -> Env.value_approximation list option

  (** The given free names must not contain any variables or continuations. *)
  val with_free_names : Name_occurrences.t -> t -> t

  (* This is intended to evaluate a distinct free_names from the one in acc, one
     must be careful to update acc afterward when necessary *)
  val eval_branch_free_names :
    t -> f:(t -> t * 'a) -> Name_occurrences.t * t * 'a

  val cost_metrics : t -> Cost_metrics.t

  val increment_metrics : Cost_metrics.t -> t -> t

  val with_cost_metrics : Cost_metrics.t -> t -> t

  (* Executes [f] in an acc with an empty cost metrics and returns the cost
     metrics for the term generated by f separately from the one in the acc. As
     for [eval_branch_free_names], the returned free_names differ from the one
     in acc *)
  val measure_cost_metrics :
    t -> f:(t -> t * 'a) -> Cost_metrics.t * Name_occurrences.t * t * 'a

  val slot_offsets : t -> Slot_offsets.t

  val code_slot_offsets : t -> Slot_offsets.t Code_id.Map.t

  val add_offsets_from_code : t -> Code_id.t -> t

  val add_set_of_closures_offsets :
    is_phantom:bool -> t -> Set_of_closures.t -> t

  val top_closure_info : t -> closure_info option

  val push_closure_info :
    t ->
    return_continuation:Continuation.t ->
    exn_continuation:Exn_continuation.t ->
    my_closure:Variable.t ->
    is_purely_tailrec:bool ->
    code_id:Code_id.t ->
    t

  val pop_closure_info : t -> closure_info * t

  val add_symbol_approximation : t -> Symbol.t -> Env.value_approximation -> t

  val find_symbol_approximation : t -> Symbol.t -> Env.value_approximation

  val symbol_approximations : t -> Env.value_approximation Symbol.Map.t
end

(** Used to represent information about a set of function declarations during
    closure conversion. (The only case in which such a set may contain more than
    one declaration is when processing "let rec".) *)
module Function_decls : sig
  module Function_decl : sig
    type unboxing_kind =
      | Fields_of_block_with_tag_zero of Flambda_kind.With_subkind.t list
      | Unboxed_number of Flambda_kind.Boxable_number.t
      | Unboxed_float_record of int

    type unboxing_return_kind = unboxing_kind * Lambda.locality_mode

    type calling_convention =
      | Normal_calling_convention
      | Unboxed_calling_convention of
          { params_unboxing : unboxing_kind option list;
            return_unboxing : unboxing_return_kind option;
            unboxed_function_slot : Function_slot.t;
            needs_region_wrapper : bool
          }

    type t

    type param =
      { name : Ident.t;
        debug_uid : Flambda_debug_uid.t;
        kind : Flambda_kind.With_subkind.t;
        attributes : Lambda.parameter_attribute;
        mode : Lambda.locality_mode
      }

    val create :
      let_rec_ident:Ident.t option ->
      let_rec_uid:Flambda_debug_uid.t ->
      function_slot:Function_slot.t ->
      kind:Lambda.function_kind ->
      params:param list ->
      params_arity:[`Complex] Flambda_arity.t ->
      removed_params:Ident.Set.t ->
      return:[`Complex] Flambda_arity.t ->
      calling_convention:calling_convention ->
      return_continuation:Continuation.t ->
      exn_continuation:IR.exn_continuation ->
      my_alloc_region:Ident.t ->
      my_region:Ident.t option ->
      my_ghost_region:Ident.t option ->
      body:(Acc.t -> Env.t -> Acc.t * Flambda.Import.Expr.t) ->
      attr:Lambda.function_attribute ->
      loc:Lambda.scoped_location ->
      fdo_entry_annotation:Fdo_annotation.With_body_hash.t ->
      free_idents_of_body:Ident.Set.t ->
      Recursive.t ->
      closure_alloc_mode:Lambda.locality_mode ->
      first_complex_local_param:int ->
      result_mode:Lambda.return_mode ->
      t

    val let_rec_ident : t -> Ident.t

    val let_rec_debug_uid : t -> Flambda_debug_uid.t

    val function_slot : t -> Function_slot.t

    val kind : t -> Lambda.function_kind

    val params : t -> param list

    val params_arity : t -> [`Complex] Flambda_arity.t

    val return : t -> [`Complex] Flambda_arity.t

    val calling_convention : t -> calling_convention

    val return_continuation : t -> Continuation.t

    val exn_continuation : t -> IR.exn_continuation

    val my_region : t -> Ident.t option

    val my_ghost_region : t -> Ident.t option

    val my_alloc_region : t -> Ident.t

    val body : t -> Acc.t -> Env.t -> Acc.t * Flambda.Import.Expr.t

    val inline : t -> Lambda.inline_attribute

    val specialise : t -> Lambda.specialise_attribute

    val poll_attribute : t -> Lambda.poll_attribute

    val regalloc_attribute : t -> Lambda.regalloc_attribute

    val regalloc_param_attribute : t -> Lambda.regalloc_param_attribute

    val cold : t -> bool

    val loop : t -> Lambda.loop_attribute

    val is_a_functor : t -> bool

    val is_opaque : t -> bool

    val zero_alloc_attribute : t -> Lambda.zero_alloc_attribute

    val stub : t -> bool

    val loc : t -> Lambda.scoped_location

    (** The counters of the entry edge of the function's code and its body hash
        (see [Fdo_from_lambda_env]), empty if it has no FDO identity. *)
    val fdo_entry_annotation : t -> Fdo_annotation.With_body_hash.t

    val recursive : t -> Recursive.t

    val closure_alloc_mode : t -> Lambda.locality_mode

    val first_complex_local_param : t -> int

    val result_mode : t -> Lambda.return_mode

    (* Like [all_free_idents], but for just one function. *)
    val free_idents : t -> Ident.Set.t
  end

  type t

  val create : Function_decl.t list -> Lambda.locality_mode -> t

  val alloc_mode : t -> Lambda.locality_mode

  val to_list : t -> Function_decl.t list

  (* All identifiers free in the given function declarations after the binding
     of parameters and function identifiers has been performed. *)
  val all_free_idents : t -> Ident.Set.t
end

open! Flambda.Import

module Expr_with_acc : sig
  type t = Acc.t * Expr.t

  val create_apply_cont : Acc.t -> Apply_cont.t -> t

  val create_apply : Acc.t -> Apply.t -> t

  val create_switch : Acc.t -> Switch.t -> t

  val create_invalid : Acc.t -> Flambda.Invalid.t -> t
end

module Apply_cont_with_acc : sig
  val create :
    Acc.t ->
    ?trap_action:Trap_action.t ->
    ?args_approx:Env.value_approximation list ->
    Continuation.t ->
    args:Simple.t list ->
    dbg:Debuginfo.t ->
    Acc.t * Apply_cont.t

  val goto : Acc.t -> Continuation.t -> Acc.t * Apply_cont.t
end

module Let_with_acc : sig
  val create :
    Acc.t -> Bound_pattern.t -> Named.t -> body:Expr.t -> Expr_with_acc.t
end

module Let_cont_with_acc : sig
  val build_recursive :
    Acc.t ->
    invariant_params:Bound_parameters.t ->
    handlers:
      ((Acc.t -> Expr_with_acc.t) * Bound_parameters.t * bool * bool)
      Continuation.Map.t ->
    body:(Acc.t -> Expr_with_acc.t) ->
    Expr_with_acc.t

  val build_non_recursive :
    ?keep_continuation_applications:bool ->
    Acc.t ->
    Continuation.t ->
    handler_params:Bound_parameters.t ->
    handler:(Acc.t -> Expr_with_acc.t) ->
    body:(Acc.t -> Expr_with_acc.t) ->
    is_exn_handler:bool ->
    is_cold:bool ->
    Expr_with_acc.t
end
