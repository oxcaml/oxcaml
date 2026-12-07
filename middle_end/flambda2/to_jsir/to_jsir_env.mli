(******************************************************************************
 *                                  OxCaml                                    *
 *                           Leo Lee, Jane Street                             *
 * -------------------------------------------------------------------------- *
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

open! Jsoo_imports.Import

(** Translation environment for Flambda to Js_of_ocaml IR translation. *)
type t

(** Create a new environment.

    [return_continuation] and [exn_continuation] refer to the top-level
    return/exception continuations, and does not change once the environment is
    created. [offsets] gives slot offsets and [all_code] gives code metadata for
    the current and external units; both are used only for wasm_of_ocaml. *)
val create :
  module_symbol:Symbol.t ->
  offsets:Exported_offsets.t ->
  all_code:Exported_code.t ->
  return_continuation:Continuation.t ->
  exn_continuation:Continuation.t ->
  t

val return_continuation : t -> Continuation.t

val exn_continuation : t -> Continuation.t

(** The number of values that the function being translated returns (see
    [To_jsir_shared.results_of_arity]). *)
val results : t -> int

(** Enter a function body, with the corresponding return and exception
    continuations, and the number of values it returns. *)
val enter_function_body :
  t ->
  return_continuation:Continuation.t ->
  exn_continuation:Continuation.t ->
  results:int ->
  t

(** Whether the code being translated is the topleel code of the compilation
    unit. *)
val at_unit_toplevel : t -> bool

(** Mark the current translation context as inside a code body exported in
    [.cmx] (see [is_code_body_exported]). *)
val enter_exported_code : t -> t

(** Whether we are translating a code body visible to other compilation units
    ([false] at toplevel). *)
val in_exported_code : t -> bool

(** Symbol corresponding to the module currently compiling. *)
val module_symbol : t -> Symbol.t

(** Map a Flambda2 continuation to the address of the corresponding block. Not
    to be used for continuations used as exception handlers (use
    [add_exn_handler]). *)
val add_continuation : t -> Continuation.t -> Jsir.Addr.t -> t

type exn_handler =
  { addr : Jsir.Addr.t;
    exn_param : Jsir.Var.t;
    extra_args : Jsir.Var.t list
  }

(** Add continuations used as exception handlers, along with its exception
    parameter and any variables used to pass in [extra_args]. *)
val add_exn_handler :
  t ->
  Continuation.t ->
  addr:Jsir.Addr.t ->
  exn_param:Jsir.Var.t ->
  extra_args:Jsir.Var.t list ->
  t

(** Map a Flambda2 variable to a JSIR variable. *)
val add_var : t -> Variable.t -> Jsir.Var.t -> t

(** Set [var] to be an alias of [alias_of]. Raises if [alias_of] is not found in
    the environment. *)
val add_var_alias_of_var_exn : t -> var:Variable.t -> alias_of:Variable.t -> t

(** Map a Flambda2 symbol to a JSIR variable, and register it to the global
    symbol table. *)
val add_symbol :
  t -> res:To_jsir_result.t -> Symbol.t -> Jsir.Var.t -> t * To_jsir_result.t

(** Symbols added through this function must be registered to the global symbol
    table after the definitions for them are added to the result, using
    [register_symbol_exn]. Otherwise, they will not be available to other
    compilation units. *)
val add_symbol_without_registering : t -> Symbol.t -> Jsir.Var.t -> t

(** Register the given symbol to the global symbol table, with an [Event] for
    [loc] before the registration. Raises if the symbol is not in the
    environment.

    Note that calling this function is usually a mistake, as most functions that
    add symbols will automatically call this function. However, it is necessary
    for [add_symbol_without_registering]. *)
val register_symbol_exn :
  t -> res:To_jsir_result.t -> ?loc:Parse_info.t -> Symbol.t -> To_jsir_result.t

(** Set [var]/[symbol] to be an alias of [alias_of]. Raises if [alias_of] is
    from the current compilation unit and is not found in the environment. *)
val add_var_alias_of_symbol_exn :
  t ->
  res:To_jsir_result.t ->
  var:Variable.t ->
  alias_of:Symbol.t ->
  t * To_jsir_result.t

val add_symbol_alias_of_var_exn :
  t ->
  res:To_jsir_result.t ->
  symbol:Symbol.t ->
  alias_of:Variable.t ->
  t * To_jsir_result.t

type code_id =
  { addr : Jsir.Addr.t;
    params : Jsir.Var.t list;
    closure : Jsir.Var.t;
    closure_bound_with_code : bool;
        (** If [true], [closure] is bound to a closure for this code where the
            code itself is defined, and every [Set_of_closures] containing this
            code reuses it. Otherwise, [closure] is bound when translating a
            [Set_of_closures] containing this code. *)
    hint : Optimization_hint.closure_hint option;
        (** The optimisation hint to attach to closures of this code. *)
    loc : Parse_info.t option;
        (** The source location to attach to closures of this code. *)
    results : int
        (** The number of values this code returns (see
            [To_jsir_shared.results_of_arity]). *)
  }

(** Map a Flambda2 code ID to the address of the corresponding JSIR block, its
    parameters, the JSIR varible corresponding to its closure, and the hint,
    location and number of results for its closures. *)
val add_code_id :
  t ->
  Code_id.t ->
  addr:Jsir.Addr.t ->
  params:Jsir.Var.t list ->
  closure:Jsir.Var.t ->
  closure_bound_with_code:bool ->
  hint:Optimization_hint.closure_hint option ->
  loc:Parse_info.t option ->
  results:int ->
  t

(** Map a Flambda2 function slot to the corresponding JSIR closure variable. *)
val add_function_slot : t -> Function_slot.t -> Jsir.Var.t -> t

(** Map a Flambda2 value slot to the corresponding JSIR closure variable. *)
val add_value_slot : t -> Value_slot.t -> Jsir.Var.t -> t

(** Return the block address for the given continuation. Raises if given an
    unbound continuation. *)
val get_continuation_exn : t -> Continuation.t -> Jsir.Addr.t

(** Return the block address and parameters for exception-handling
    continuations. Raises if given an unbound exception handler. *)
val get_exn_handler_exn : t -> Continuation.t -> exn_handler

(** Return the JSIR variable for the given Flambda variable. Raises if given an
    unbound variable. *)
val get_var_exn : t -> Variable.t -> Jsir.Var.t

(** Return the JSIR variable for the given Flambda symbol.

    If the symbol is from the current compilation unit, we look it up in the
    environment; otherwise, we fetch it from the global symbol table (or with
    [caml_get_global] for module blocks) once, at the start of the entry block,
    and reuse that variable for every use. *)
val get_symbol :
  t ->
  res:To_jsir_result.t ->
  Symbol.t ->
  (Jsir.Var.t * To_jsir_result.t) option

val get_symbol_exn :
  t -> res:To_jsir_result.t -> Symbol.t -> Jsir.Var.t * To_jsir_result.t

(** Return the block address, parameter variables and closure variable
    corresponding to the given [Code_id.t]. Raises if the code ID is not in the
    environment. *)
val get_code_id_exn : t -> Code_id.t -> code_id

(** Return the variable corresponding to a function slot. *)
val get_function_slot : t -> Function_slot.t -> Jsir.Var.t option

val get_function_slot_exn : t -> Function_slot.t -> Jsir.Var.t

(** Return the variable corresponding to a value slot. *)
val get_value_slot : t -> Value_slot.t -> Jsir.Var.t option

val get_value_slot_exn : t -> Value_slot.t -> Jsir.Var.t

(** These functions first check whether the given item exists in the
    environment. If it exists, the environment is unchanged. Otherwise, we
    create a fresh variable, and add the mapping to the environment. *)

val add_function_slot_if_not_found : t -> Function_slot.t -> t

val add_value_slot_if_not_found : t -> Value_slot.t -> t

(** Keep track of the [my_closure] of the current code block being translated,
    and maintain a mapping to its JSIR equivalent. *)
val set_my_closure : t -> Variable.t -> Jsir.Var.t -> t

val is_my_closure : t -> Variable.t -> bool

(** {2 Closures for wasm_of_ocaml}

    For wasm_of_ocaml, closures use [Jsir.Code], [Jsir.Set_of_closures], etc.,
    rather than [add_code_id], [add_function_slot], [add_value_slot] and their
    accessors. *)

(** Number of unarized JSIR parameters (excluding the closure). *)
val code_arity : Code_metadata.t -> int

(** The number of values that a function of result arity [arity] returns in
    JSIR, and that a call of return arity [arity] binds: one for each unarised
    result, with [Return_multi] and [Let_multi] when there are several. A
    function with no unarised result returns one dummy value. *)
val results_of_arity : _ Flambda_arity.t -> int

(** Number of values the code returns in JSIR (see [results_of_arity]). *)
val code_results : Code_metadata.t -> int

val declare_code :
  res:To_jsir_result.t ->
  Code_id.t ->
  Code_metadata.t ->
  To_jsir_result.t * To_jsir_result.code

(** Return the code record for a code ID, declaring it from [all_code] if needed
    so code of the current unit can be referenced before its definition. *)
val get_code_exn :
  t ->
  res:To_jsir_result.t ->
  Code_id.t ->
  To_jsir_result.code * To_jsir_result.t

val code_metadata_exn : t -> Code_id.t -> Code_metadata.t

(** Whether the code's body is exported in the [.cmx] file (it is in
    [reachable_names] and its body is present in [all_code]), so other
    compilation units can inline it. *)
val is_code_body_exported : t -> res:To_jsir_result.t -> Code_id.t -> bool

(** [true] when the code is never partially applied
    ([First_complex_local_param.Never_partially_applied]). The reaper may change
    its calling convention so its closures hold
    [To_jsir_result.invalid_code_var], and callers must use [Jsir.Apply_code].
*)
val closures_cannot_be_applied : Code_metadata.t -> bool

(** Returns [None] for a dead function slot (absent from every set of closures);
    raises if the slot is missing from [offsets]. *)
val function_slot_offset : t -> Function_slot.t -> Jsir.function_slot option

(** Returns [None] for a dead value slot (absent from every set of closures);
    raises if the slot is missing from [offsets]. *)
val value_slot_offset : t -> Value_slot.t -> int option
