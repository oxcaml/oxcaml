(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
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

(** Construction of the compilation unit around the code of its declarations.
    This covers the definitions in dependency order, the constants and
    initialisers, the module block and the string literals. *)

module RE = Flambda2_simplify.Rebuilt_expr

(** The translated unit. *)
type t

(** [function_code] returns the code of a function. If the function is defined
    recursively, [recursive_group] lists the functions of its recursive group.
    If [finish] is [Some (ty, f)], the translated body computes a value of type
    [ty], and [f] turns that value into code that returns the result of the
    function.

    [code] translates the code that computes a constant. [erased_code] returns
    the code of {!Lcnf_globals.erased}.

    This function is called once. The functions below must be called after it,
    since they return information recorded during the translation. *)
val create :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  Lcnf.t ->
  module_symbol:Symbol.t ->
  return_continuation:Continuation.t ->
  function_code:
    (recursive_group:string list option ->
    finish:(Lcnf.ty * (Lcnf_env.t -> Simple.t -> RE.t)) option ->
    Lcnf.decl ->
    Code_id.t ->
    Lcnf.code ->
    Code.t) ->
  code:(Lcnf_env.t -> Lcnf.code -> RE.t) ->
  erased_code:(unit -> Code.t) ->
  t

(** Raises {!Lcnf.Error} if some code could not be translated, or if Lean
    provided no code for a declaration. With [-lean-stub-missing-externs], this
    function instead reports each such problem as an alert of kind
    [lean_unsupported], which [-alert] controls. The program then fails at run
    time if it reaches the code concerned. *)
val report_problems : Lcnf_globals.t -> Lcnf.t -> unit

(** The other units with which this one must be linked. These are the units that
    it refers to and the units named by the driver (see
    [Oxcaml_flags.lean_required_units]). *)
val required_globals : Lcnf_globals.t -> Compilation_unit.t list

(** No code allocates closures, so each code ID maps to empty slot offsets. *)
val code_slot_offsets : Lcnf_globals.t -> Slot_offsets.t Code_id.Map.t

(** The code of the unit, which ends by returning the module block. *)
val body : t -> RE.t

(** The size of the module block. The block has one field for each root
    declaration, in the order of the file, followed by one for each of the
    {!exported_symbols}. *)
val module_block_size : t -> int

(** The symbols that units compiled from other Lean modules may refer to. These
    are the symbols of the functions and constants defined by this unit,
    excluding closed terms. *)
val exported_symbols : t -> Symbol.t list
