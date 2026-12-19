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

(** Construction of the compilation unit around the code of its declarations:
    the definitions in dependency order, the constants and initialisers, the
    module block and the string literals. *)

module RE = Flambda2_simplify.Rebuilt_expr

(** The translated unit. *)
type t

(** [function_code] gives the code of a function: if it is defined recursively,
    [recursive_group] names the functions being defined with it; with [finish],
    the body computes a value of the given type, which that function turns into
    code returning the function's result. [code] translates the code that
    computes a constant. [erased_code] gives the code of {!Lcnf_globals.erased}.
    This is called once, after which the functions below say what the
    translation came across. *)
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

(** Without [-lean-stub-missing-externs], fails with {!Lcnf.Error} if there was
    code that cannot be translated or a declaration that Lean gave no code for;
    with it, such code fails if it is reached, and this only says so on the
    standard error. *)
val report_problems : Lcnf_globals.t -> Lcnf.t -> unit

(** The other units that this one refers to. *)
val required_globals : Lcnf_globals.t -> Compilation_unit.t list

(** No code allocates closures, so no code has any slots of its own. *)
val code_slot_offsets : Lcnf_globals.t -> Slot_offsets.t Code_id.Map.t

(** The code of the unit, which ends by returning the module block. *)
val body : t -> RE.t

(** The size of the module block: one field for each root declaration, in the
    order of the file, followed by one for each of {!exported_symbols}. *)
val module_block_size : t -> int

(** The symbols that units compiled from other Lean modules may refer to: those
    of the functions and constants that this unit defines, other than closed
    terms. *)
val exported_symbols : t -> Symbol.t list
