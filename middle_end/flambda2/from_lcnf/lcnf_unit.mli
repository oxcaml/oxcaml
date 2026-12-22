(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

(** The translated unit. *)
type t

(** Translates the declarations of a unit. The environment is that of the code
    which initialises the unit. The facts that the translation records in the
    accumulator are complete when this function returns. *)
val create :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  Lcnf_env.t ->
  Lcnf.t ->
  module_symbol:Symbol.t ->
  return_continuation:Continuation.t ->
  t

(** The code of the unit, which ends by returning the module block. *)
val body : t -> Flambda2_simplify.Rebuilt_expr.t

(** The size of the module block. The block has one field for each root
    declaration, in the order of the file, followed by one for each of the
    {!exported_symbols}. *)
val module_block_size : t -> int

(** The symbols that units compiled from other Lean modules may refer to. These
    are the symbols of the functions and constants defined by this unit,
    excluding closed terms. *)
val exported_symbols : t -> Symbol.t list
