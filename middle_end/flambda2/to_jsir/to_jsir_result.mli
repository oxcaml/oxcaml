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

(** Result structure used during Flambda to Js_of_ocaml IR translation. *)

(** An accumulator for the JSIR blocks and instructions.

    Values of type [t] store complete/archived blocks, as well as a stack of
    "current" blocks that is still being worked on. *)

type t

(** Create a new result structure. It is not initialised with any blocks.
    [reachable_names] are the names of this unit that other compilation units
    may refer to. *)
val create : reachable_names:Name_occurrences.t -> t

(** Add a [Jsir.instr] to the top of the stack of current blocks and return the
    address of the new block. This function raises if there are no blocks being
    worked on. *)
val add_instr_exn : t -> Jsir.instr -> t

(** The [Parse_info.t] for the start or the end of [dbg], or [None] if [dbg] has
    no location or if [Clflags.debug] is not set. *)
val parse_info_of_debuginfo :
  Debuginfo.t -> pos:[`Start | `End] -> Parse_info.t option

(** Add an [Event] for the start or the end of [dbg], replacing an [Event]
    immediately preceding it. Raises if there are no blocks being worked on. *)
val add_event_exn : t -> Debuginfo.t -> pos:[`Start | `End] -> t

(** Like [add_event_exn], for a location that is already a [Parse_info.t]. *)
val add_event_at_exn : t -> Parse_info.t -> t

(** Like [add_instr_exn], for an instruction that is a call. If run within
    [with_debuginfo_exn], the instruction is surrounded by [Event]s for the
    start and the end of the debuginfo. *)
val add_call_exn : t -> Jsir.instr -> t

(** Run [f] so that the calls it adds with [add_call_exn] are preceded by an
    [Event] for the start of [dbg] and, if [event_after], followed by one for
    its end. [event_after] should be [false] for a call that ends its block with
    [Return]. *)
val with_debuginfo_exn :
  t -> Debuginfo.t -> event_after:bool -> f:(t -> 'a * t) -> 'a * t

(** Push a new block to the stack of current blocks. *)
val new_block : t -> params:Jsir.Var.t list -> t * Jsir.Addr.t

(** Return a new address without actually creating a block corresponding to that
    address. This is used for recursive continuations, where we need to use the
    address of a continuation before actually translating the body. The caller
    should promise that they call [new_block_with_addr] with the returned
    address at some point before [to_program_exn] is called. *)
val reserve_address : t -> t * Jsir.Addr.t

(** Make a new block, but using [addr]. Raises if [addr] is not a reserved
    address. *)
val new_block_with_addr_exn :
  t -> params:Jsir.Var.t list -> addr:Jsir.Addr.t -> t

(** End the block at the top of the current stack, setting [last] to the given
    argument. This function raises if there are no blocks being worked on. *)
val end_block_with_last_exn : t -> Jsir.last -> t

(** Create a block for the invalid arms of a switch, which raises. As it defines
    a variable, it must only be used within one function. *)
val new_invalid_switch_block : t -> t * Jsir.Addr.t

(** Get a public method and return the function. *)
val get_public_method :
  t -> obj:Jsir.Var.t -> field:Jsir.Var.t -> t * Jsir.Var.t

(** Register the fact that we import the given compilation unit (either its
    toplevel module, with [caml_get_global], or one of its symbols from the
    symbol table). This is used to inform Js_of_ocaml that the compilation unit
    must be linked before this one. *)
val import_compilation_unit : t -> Compilation_unit.t -> t

(** The name under which a compilation unit registers its module block and its
    symbols. *)
val compilation_unit_name : Compilation_unit.t -> string

(** Register [var] as the value of [symbol] in the global symbol table, so that
    other compilation units can fetch it, with an [Event] for [loc] before the
    registration, and record it as an export of the unit. Does nothing for
    symbols that no other unit can refer to (those not in [reachable_names]).
    Module symbols are only recorded as exports, as they are fetched with
    [caml_get_global] instead. *)
val register_symbol : t -> ?loc:Parse_info.t -> Symbol.t -> Jsir.Var.t -> t

(** The variable holding the value of [symbol], which must be from another
    compilation unit. On the first call for a given symbol, the expression
    fetching it is bound to a fresh variable at the start of the entry block.
    Later calls return the same variable without emitting anything. The
    compilation unit of the symbol is recorded as an import. *)
val external_symbol_var : t -> Symbol.t -> t * Jsir.Var.t

(** Whether [code_id] is in [reachable_names] (its metadata is in [.cmx] and
    other units may refer to it). *)
val is_code_reachable : t -> Code_id.t -> bool

(** Mark [code_id] so [to_program_exn] exports its [Jsir.Code] under its linkage
    name (matching [Jsir.External_code]). No-op for external code or code not in
    [reachable_names]. *)
val export_code : t -> Code_id.t -> t

type code =
  { code_var : Jsir.Var.t;
        (** Bound to [Jsir.Code] for this unit, or [Jsir.External_code] for
            another unit. *)
    arity : int;  (** Number of parameters, excluding the closure. *)
    results : int;
        (** Number of values the code returns (see
            [To_jsir_env.results_of_arity]). *)
    loc : Parse_info.t option
        (** Source location for the closures of this code. *)
  }

val find_code : t -> Code_id.t -> code option

(** Declare a fresh code variable for an undeclared code ID (raises if already
    declared). Current-unit code may be declared before its [Jsir.Code] is bound
    and confirmed with [define_code_exn]. External code binds a
    [Jsir.External_code] in the entry prelude and records the unit as an import.
*)
val declare_code :
  t ->
  Code_id.t ->
  arity:int ->
  results:int ->
  loc:Parse_info.t option ->
  t * code

(** Mark a declared current-unit code ID as bound to its [Jsir.Code]. Raises if
    undeclared, external, or already defined. *)
val define_code_exn : t -> Code_id.t -> t

(** A wasm_of_ocaml code variable of [arity] parameters (excluding the closure)
    and [results] returned values that raises when called, bound once per arity
    and number of results in the entry prelude. Used for closures never called
    indirectly (deleted code, or code whose arity or number of results differs
    from its function slot). *)
val invalid_code_var : t -> arity:int -> results:int -> t * Jsir.Var.t

(** Record that [bound_var], a variable created ahead of its definition, refers
    to [defining_var]. All instances of [bound_var] will later be substituted
    with [defining_var] (or following the chain of aliases if [defining_var] is
    an alias itself. Raises if [bound_var] was already registered. *)
val add_var_alias_exn :
  t -> bound_var:Jsir.Var.t -> defining_var:Jsir.Var.t -> t

type var_binding =
  { bound_var : Jsir.Var.t;
    defining_var : Jsir.Var.t
  }

val add_var_aliases_exn : t -> var_binding list -> t

type program =
  { program : Jsir.program;
    imported_compilation_units : Compilation_unit.Set.t;
    symbol_imports : (Jsir.Var.t * Symbol.t) list;
        (** The variables bound at the start of the entry block to the symbols
            of other compilation units (excluding predefined exceptions), for
            the linker to replace with the exporting unit's variables. *)
    symbol_exports : (Symbol.t * Jsir.Var.t) list
        (** The symbols of this unit that other compilation units may fetch
            (including the module symbol), with the variables holding their
            values. *)
  }

(** Create a [program] with the blocks in the result, including the current
    block. This function raises if there are still blocks being worked on, if
    there is a reserved address that has not been used yet, or if a code ID was
    declared but not defined. *)
val to_program_exn : t -> program
