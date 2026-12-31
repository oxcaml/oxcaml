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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Dispatch on the constructor of a value. *)

(** The continuation to jump to for a constructor, and its arguments. *)
type arm

(** The arm for a constructor, which jumps to the continuation with the given
    arguments. *)
val arm : Lcnf_ctor.t -> Continuation.t -> Simple.t list -> arm

(** The arms for the constructors named by a match, followed by one arm for each
    other constructor of the type if the match has a default. Returns [None] if
    the match has a default but the constructors of the type are not known. *)
val arms_with_default :
  all_ctors:Lcnf_ctor.t list ->
  explicit_arms:arm list ->
  default_cont:Continuation.t option ->
  arm list option

(** Jumps to the arm for the constructor of [scrutinee]. The scrutinee is a
    value represented as stated in {!Lcnf_ctor} or, if [ty] is a scalar type,
    the index of the constructor. *)
val dispatch :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  Lcnf_env.t ->
  scrutinee:Simple.t ->
  ty:Lcnf.ty ->
  arm list ->
  Flambda2_simplify.Rebuilt_expr.t
