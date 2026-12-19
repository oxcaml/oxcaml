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

(** Dispatch on the constructor of a value. *)

module RE = Flambda2_simplify.Rebuilt_expr

(** Where to go, and with what arguments, for a constructor. *)
type arm

(** The arm for a constructor, which goes to the continuation with the given
    arguments. *)
val arm : Lcnf_ctor.t -> Continuation.t -> Simple.t list -> arm

(** The arms of a match: those for the constructors it names, then, if it has a
    default, one for each other constructor of the type. Returns [None] if the
    latter are needed but the constructors of the type are not known. *)
val arms_with_default :
  all_ctors:Lcnf_ctor.t list ->
  explicit_arms:arm list ->
  default_cont:Continuation.t option ->
  arm list option

(** Jumps to the arm for the constructor of [scrutinee]: a value represented as
    {!Lcnf_ctor} says or, if [ty] is a scalar type, the index of the
    constructor. *)
val dispatch :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  scrutinee:Simple.t ->
  ty:Lcnf.ty ->
  arm list ->
  RE.t
