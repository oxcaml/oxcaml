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

module RE = Flambda2_simplify.Rebuilt_expr

(** Translates code that returns to the return continuation of the environment.
*)
val code : Lcnf_globals.t -> Lcnf_env.t -> Lcnf.code -> RE.t

(** The [function_code] of {!Lcnf_unit.create}. References to the functions of
    [recursive_group] are coerced to the next recursion depth, which is how
    Flambda 2 identifies recursive uses. *)
val function_code :
  Lcnf_globals.t ->
  recursive_group:string list option ->
  finish:(Lcnf.ty * (Lcnf_env.t -> Simple.t -> RE.t)) option ->
  Lcnf.decl ->
  Code_id.t ->
  Lcnf.code ->
  Code.t

(** The code of {!Lcnf_globals.erased}. *)
val erased_code : Lcnf_globals.t -> Code.t
