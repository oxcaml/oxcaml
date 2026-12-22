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

(** Translation of the code of declarations. *)

(** Translates code that returns to the return continuation of the environment.
*)
val code :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  Lcnf_env.t ->
  Lcnf.code ->
  Flambda2_simplify.Rebuilt_expr.t

(** A function that the unit defines for a declaration. *)
type function_definition

(** The definition of a function for [decl]. [params] are the parameters of the
    function. If there are none, the function computes a closed term, and takes
    one parameter of type [Void]. For the function that computes a closed term
    when it is first used, [cell] is the index at which the value is stored, and
    its type. The function then stores the value, boxed, and returns the stored
    value. *)
val create_function_definition :
  decl:Lcnf.decl ->
  ids:Lcnf_globals.function_identifiers ->
  params:Lcnf.binder list ->
  result:Lcnf.ty ->
  inline:Lcnf.inline_attribute ->
  body:Lcnf.code ->
  cell:(int * Lcnf.ty) option ->
  function_definition

(** The declaration for which the function is defined. *)
val decl : function_definition -> Lcnf.decl

(** The identifiers of the function. *)
val ids : function_definition -> Lcnf_globals.function_identifiers

(** The code of a function. If the function is defined recursively,
    [recursive_group] contains the functions of its recursive group. *)
val function_code :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  recursive_group:Lcnf.Name.Set.t option ->
  function_definition ->
  Code.t

(** The code of {!Lcnf_acc.erased}. *)
val erased_code : Lcnf_acc.t -> Lcnf_globals.t -> Code.t
