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

    [offsets] gives the native closure layout used to index closure environments
    (see [To_jsir_set_of_closures]). [return_continuation] and
    [exn_continuation] refer to the top-level return/exception continuations,
    and does not change once the environment is created. *)
val create :
  offsets:Exported_offsets.t ->
  module_symbol:Symbol.t ->
  return_continuation:Continuation.t ->
  exn_continuation:Continuation.t ->
  t

val return_continuation : t -> Continuation.t

val exn_continuation : t -> Continuation.t

(** Enter a function body, with the corresponding return and exception
    continuations. *)
val enter_function_body :
  t ->
  return_continuation:Continuation.t ->
  exn_continuation:Continuation.t ->
  t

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

type uninstantiated_code =
  { closure : Jsir.Var.t;
        (** The closure variable bound inside the uninstantiated closure. *)
    projected_function_slots : Function_slot.Set.t
        (** Function slots projected by this code (over-approximated from its
            free names). *)
  }

(** How a piece of Flambda code is represented in JSIR. *)
type code_kind =
  | Shared
      (** Does not use [my_closure]. [fn] is the closure itself and is reused by
          every set of closures containing this code. *)
  | Uninstantiated of uninstantiated_code
      (** Uses [my_closure]. [fn] is an uninstantiated closure that takes an
          environment block and returns the instantiated closure. *)

type code =
  { fn : Jsir.Var.t;
        (** The JSIR function bound where the code is defined (that is, either
            the shared closure or the uninstantiated closure). *)
    kind : code_kind;
    loc : Parse_info.t option
  }

(** Map a Flambda2 code ID to its JSIR code representation. *)
val add_code_id : t -> Code_id.t -> code -> t

(** Record a statically allocated set of closures under each of its closure
    symbols, so projections from those symbols can be resolved statically. *)
val add_static_set_of_closures :
  t -> closure_symbols:Symbol.t Function_slot.Lmap.t -> Set_of_closures.t -> t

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

(** Return the JSIR representation of [code_id]. Raises if not in the
    environment. *)
val get_code_id_exn : t -> Code_id.t -> code

(** Return the closure symbols and [Set_of_closures.t] of a statically allocated
    closure symbol of the current unit, or [None] if not found. *)
val get_static_set_of_closures :
  t -> Symbol.t -> (Symbol.t Function_slot.Lmap.t * Set_of_closures.t) option

(** The index of a function slot in closure environments (from
    [Exported_offsets]), or [None] if the slot is dead. Raises if the slot has
    no offset. *)
val function_slot_index : t -> Function_slot.t -> int option

(** The index of a value slot in closure environments (from [Exported_offsets]),
    or [None] if the slot is dead. Raises if the slot has no offset. *)
val value_slot_index : t -> Value_slot.t -> int option

(** Record the [my_closure] variable of the function currently being translated,
    mapping it to its JSIR closure variable, and its environment parameter
    ([None] for [Shared] code). *)
val set_my_closure :
  t -> Variable.t -> Jsir.Var.t -> environment:Jsir.Var.t option -> t

(** Whether [var] is the [my_closure] variable of the function currently being
    translated. *)
val is_my_closure : t -> Variable.t -> bool

(** The environment parameter of the function currently being translated. Raises
    if no function is being translated or if it is [Shared]. *)
val my_closure_environment_exn : t -> Jsir.Var.t
