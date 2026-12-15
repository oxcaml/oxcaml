(* -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

[@@@ocaml.warning "+a-40-41-42"]

module DLL = Doubly_linked_list
module Int = Numbers.Int
module V = Backend_var
module VP = Backend_var.With_provenance

type trap_stack_info =
  | Unreachable
  | Reachable of Operation.trap_stack

type static_handler =
  { regs : Reg.t array list;
    traps_ref : trap_stack_info ref;
    label : Label.t
  }

type environment =
  { vars :
      (Reg.t array * V.Provenance.t option * Asttypes.mutable_flag) V.Map.t;
    static_exceptions : static_handler Static_label.Map.t;
    trap_stack : Operation.trap_stack;
    tailrec_label : Label.t;
    phantom_lets : V.Set.t;
    all_phantom_lets :
      (V.Provenance.t option * Cfg.phantom_defining_expr) V.Map.t ref
        (** Accumulates every phantom let encountered in the current function
            (unlike [phantom_lets], which is scoped). The [ref] is created
            afresh by [env_create], once per function, and shared between all
            environments derived from that environment; it is read at the end of
            function construction by [phantom_lets_for_fundecl]. *)
  }

val env_create : tailrec_label:Label.t -> environment

val env_add :
  ?mut:Asttypes.mutable_flag ->
  VP.t ->
  Reg.t array ->
  environment ->
  environment

val env_add_phantom_let :
  VP.t -> Cmm.phantom_defining_expr option -> environment -> environment

val phantom_lets_for_fundecl :
  environment ->
  (V.Provenance.t option * Cfg.phantom_defining_expr) Backend_var.Map.t

val env_add_static_exception :
  Static_label.t ->
  Reg.t array list ->
  environment ->
  Label.t ->
  environment * trap_stack_info ref

val env_find : V.Map.key -> environment -> Reg.t array

val env_find_mut :
  V.Map.key -> environment -> Reg.t array * Backend_var.Provenance.t option

val env_find_regs_for_exception_extra_args :
  Cmm.trywith_shared_label -> environment -> Reg.t array list

val env_find_static_exception : Static_label.t -> environment -> static_handler

val env_set_trap_stack : environment -> Operation.trap_stack -> environment

(** The debuginfo of the terminator testing the condition [test] of a
    [Cifthenelse] whose own debuginfo is [dbg]: [dbg], or failing that, the
    debuginfo of the operation computing the condition. *)
val dbg_of_test : Cmm.expression -> Debuginfo.t -> Debuginfo.t

val phantom_vars_from_env : environment -> V.Set.t option

val print_traps : Format.formatter -> Operation.trap_stack -> unit

val set_traps :
  Lambda.static_label ->
  trap_stack_info ref ->
  Operation.trap_stack ->
  Cmm.trap_action list ->
  unit

val set_traps_for_raise : environment -> unit

val trap_stack_is_empty : environment -> bool

val pop_all_traps : environment -> Cmm.trap_action list

val select_mutable_flag : Asttypes.mutable_flag -> Operation.mutable_flag

(** The body of a function, prepared for instruction selection:
    [Cconst_tagged_int] becomes an integer constant, and a [Cword_cast] is
    removed where no register needs the type that the cast asks for: where its
    argument is known to be in a register of that type, and where it is a cast
    to a type that the GC ignores and an operation, an exit or the return of the
    function only reads its result. The patterns of instruction selection need
    not see through such casts.

    [invalid_returns] is whether instruction selection gives [Cinvalid] a
    result, which it does where the zero-alloc check is enabled.

    Instruction selection must give the result of each remaining [Cword_cast ty]
    a register of type [Reg_type.of_cmm_component ty]: the register of the
    result of its argument, if [cast_can_type_result_of] the operation that
    computes it, and otherwise a new register that the argument is moved into if
    it is in a register of another type. *)
val erase_word_types : Cmm.fundecl -> invalid_returns:bool -> Cmm.expression

(** To be called where instruction selection is about to move the argument of
    [Cword_cast ty] into a register of the type of the cast: a separate move
    that retypes the result of the cast. It does nothing unless
    [-dcheck-cast-moves] is set.

    A selector gets here when it selects a cast whose argument is in a register
    of another type and is not the result of an operation for which
    [cast_can_type_result_of] holds. It never selects a cast that
    [erase_word_types] removes. The selector needs some of these moves: for
    example, for a value that may be a heap block, or a pointer into a heap
    block, that is cast to a naked integer and bound. The check rejects these
    casts too. When it fires, first see whether the Cmm can avoid the move. If
    the move is needed, a test can opt out of the check by resetting
    [OCAMLPARAM], as [testsuite/tests/cmm-check-types/write_barrier.ml] does.

    That move is not every cost that a cast can have. The check does not see the
    moves that later passes insert, or an operation that is computed twice
    because its two results are in registers of different types.

    @raise Location.Error under [-dcheck-cast-moves]. *)
val reject_cast_move :
  function_name:string ->
  Cmm.machtype_component ->
  Cmm.expression ->
  Debuginfo.t ->
  unit

(** Whether instruction selection can give the result of an operation the type
    of a cast that is applied to it, so that the cast takes no move. *)
val cast_can_type_result_of : Cmm.operation -> bool

(** The type of the result of an operation. For [Cadda] this is [Addr]; use
    [pointer_sum_type] for the type that accounts for the base. *)
val oper_result_type : Cmm.operation -> Cmm.machtype

(** The type of the sum of an offset and a base in a register of the given type:
    [Out_of_heap_data_pointer] if the register holds an integer, or a value or a
    pointer that the GC can ignore ([Bits64], [Out_of_heap_val],
    [Out_of_heap_data_pointer]), and [Addr] otherwise. *)
val pointer_sum_component : Reg_type.t -> Cmm.machtype_component

(** The type of [Cadda (base, offset)]: [pointer_sum_component] of the register
    of [base]. [None] if the type of that register does not follow from the
    shape of [base]: instruction selection then evaluates [base] into a
    register, so that it never assumes the type of a base. [reg_types_of_var]
    gives the types of the registers of a variable. *)
val pointer_sum_type :
  reg_types_of_var:(Backend_var.t -> Reg_type.t array option) ->
  base:Cmm.expression ->
  Cmm.machtype option

val size_component : Cmm.machtype_component -> int

val size_machtype : Cmm.machtype -> int

(** The number of bytes that a register of the given type occupies where
    registers are laid out one after another in memory, for example as the
    fields of a new block. For [Float32] this is the size of a float, more than
    the four bytes that a store with [chunk_of_reg_type] writes. *)
val size_reg_type : Reg_type.t -> int

(** Fresh registers to hold a Cmm value of the given type. *)
val create_regs : Cmm.machtype -> Reg.t array

(** Like [create_regs], naming the registers after [id]. *)
val create_regs_with_id : id:Ident.t -> Cmm.machtype -> Reg.t array

(** Compute the size in bytes of a (simple) Cmm expression, using [size_of_var]
    to determine the size of free variables. *)
val size_expr_with : size_of_var:(Backend_var.t -> int) -> Cmm.expression -> int

val size_expr : environment -> Cmm.expression -> int

val current_function_name : string ref

val current_function_is_check_enabled : bool ref

module Effect : sig
  type t =
    | None
    | Raise
    | Arbitrary

  val join : t -> t -> t

  val pure : t -> bool
end

module Coeffect : sig
  type t =
    | None
    | Read_mutable
    | Arbitrary

  val join : t -> t -> t

  val copure : t -> bool
end

module Effect_and_coeffect : sig
  type t

  val none : t

  val arbitrary : t

  val effect_ : t -> Effect.t

  val coeffect : t -> Coeffect.t

  val pure_and_copure : t -> bool

  val effect_only : Effect.t -> t

  val coeffect_only : Coeffect.t -> t

  val create : Effect.t -> Coeffect.t -> t

  val join : t -> t -> t

  val join_list_map : 'a list -> ('a -> t) -> t
end

val select_effects : Cmm.effects -> Effect.t

val select_coeffects : Cmm.coeffects -> Coeffect.t

module Or_never_returns : sig
  type 'a t =
    | Ok of 'a
    | Never_returns

  module Syntax : sig
    val ( let* ) : 'a t -> ('a -> 'b t) -> 'b t

    val ( let** ) : 'a t -> ('a -> unit) -> unit
  end
end

(** Prepare the arguments [exp_list] of an operation for right-to-left
    evaluation (as required by the Flambda [Un_anf] pass, and to be consistent
    with the bytecode compiler). Expressions that may safely be deferred (per
    their (co)effects and [is_simple_expr]) are returned unchanged for the
    caller to evaluate in place; every other expression is evaluated immediately
    (right to left) via [emit] and replaced by a fresh [Cvar] whose binding is
    recorded in the environment by [bind_result]. *)
val emit_parts_list :
  effects_of:(Cmm.expression -> Effect_and_coeffect.t) ->
  is_simple_expr:(Cmm.expression -> bool) ->
  emit:('env -> Cmm.expression -> 'value array Or_never_returns.t) ->
  bind_result:('env -> Backend_var.t -> 'value array -> 'env) ->
  'env ->
  Cmm.expression list ->
  (Cmm.expression list * 'env) Or_never_returns.t

(** The memory chunk to use when storing one component of a value, e.g. when
    initialising the fields of a freshly allocated block ([emit_stores]). *)
val chunk_of_machtype_component : Cmm.machtype_component -> Cmm.memory_chunk

(** Like [chunk_of_machtype_component], for a component held in a register of
    the given type. It is for the stores that instruction selection emits: it
    does not accept [Gc_rootx2], which only exists after selection, and fails on
    it. *)
val chunk_of_reg_type : Reg_type.t -> Cmm.memory_chunk

(** Whether moving a call result out of its ABI location [src] into [dst] needs
    a [Reinterpret_cast Mask_of_int64] rather than a plain [Move]. [Proc] types
    a C-ABI mask location as [Bits64] so that whoever materializes ABI locations
    inserts the conversion; targets with mask registers type it [Mask]. *)
val result_needs_mask_of_int64 : Reg.t -> Reg.t -> bool

val float_test_of_float_comparison :
  Cmm.float_width ->
  Scalar.Float_comparison.t ->
  label_false:Label.t ->
  label_true:Label.t ->
  Cfg.float_test

val int_test_of_integer_comparison :
  Scalar.Integer_comparison.t ->
  immediate:int option ->
  label_false:Label.t ->
  label_true:Label.t ->
  Cfg.int_test

val terminator_of_test :
  Operation.test -> label_false:Label.t -> label_true:Label.t -> Cfg.terminator

module Stack_offset_and_exn : sig
  val update_cfg : Cfg.t -> unit
end

val make_stack_offset : int -> Cfg.basic

val make_name_for_debugger :
  ident:Ident.t ->
  which_parameter:int option ->
  provenance:Backend_var.Provenance.t option ->
  regs:Reg.t array ->
  Cfg.basic

val make_const_int : nativeint -> Operation.t

val make_const_float32 : int32 -> Operation.t

val make_const_float : int64 -> Operation.t

val make_const_vec128 : Cmm.vec128_bits -> Operation.t

val make_const_vec256 : Cmm.vec256_bits -> Operation.t

val make_const_vec512 : Cmm.vec512_bits -> Operation.t

val make_const_symbol : Cmm.symbol -> Operation.t

val insert_debug :
  environment ->
  Sub_cfg.t ->
  Cfg.basic ->
  Debuginfo.t ->
  Reg.t array ->
  Reg.t array ->
  unit

val insert_op_debug_returning_id :
  environment ->
  Sub_cfg.t ->
  Operation.t ->
  Debuginfo.t ->
  Reg.t array ->
  Reg.t array ->
  InstructionId.t

val insert :
  environment -> Sub_cfg.t -> Cfg.basic -> Reg.t array -> Reg.t array -> unit

val insert' :
  environment ->
  Sub_cfg.t ->
  Cfg.terminator ->
  Reg.t array ->
  Reg.t array ->
  unit

val insert_debug' :
  environment ->
  Sub_cfg.t ->
  Cfg.terminator ->
  Debuginfo.t ->
  Reg.t array ->
  Reg.t array ->
  unit

val insert_op_debug' :
  environment ->
  Sub_cfg.t ->
  Cfg.terminator ->
  Debuginfo.t ->
  Reg.t array ->
  Reg.t array ->
  Reg.t array

val insert_move : environment -> Sub_cfg.t -> Reg.t -> Reg.t -> unit

val insert_moves :
  environment -> Sub_cfg.t -> Reg.t array -> Reg.t array -> unit

val insert_move_args :
  environment -> Sub_cfg.t -> Reg.t array -> Reg.t array -> int -> unit

(** For a call, return the args to actually pass on the stack/regs (which skips
    the function-pointer arg for [Indirect]), the matching hard-reg locations,
    and the stack offset. *)
val call_arg_locations :
  Cfg.func_call_operation -> Reg.t array -> Reg.t array * Reg.t array * int

(** Prepends the function-pointer argument, if there is one. *)
val call_arg_for_terminator :
  Cfg.func_call_operation -> Reg.t array -> Reg.t array -> Reg.t array

val insert_move_results :
  environment -> Sub_cfg.t -> Reg.t array -> Reg.t array -> int -> unit

val maybe_emit_naming_op :
  environment ->
  Sub_cfg.t ->
  bound_name:Backend_var.With_provenance.t option ->
  Reg.t array ->
  unit

val join :
  environment ->
  Reg.t array Or_never_returns.t ->
  Sub_cfg.t ->
  Reg.t array Or_never_returns.t ->
  Sub_cfg.t ->
  bound_name:Backend_var.With_provenance.t option ->
  Reg.t array Or_never_returns.t

val join_array :
  environment ->
  (Reg.t array Or_never_returns.t * Sub_cfg.t) array ->
  bound_name:Backend_var.With_provenance.t option ->
  Reg.t array Or_never_returns.t

val basic_op : Operation.t -> Cfg.basic_or_terminator
