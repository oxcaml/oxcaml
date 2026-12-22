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

(** The environment at a point in the code being translated. *)

(** The environment used when translating a declaration's code. Each variable is
    bound only once, as checked by {!Lcnf.read_file}, so entries are never
    removed. *)
type t

(** The environment at the start of a function's code, with no variables bound.
*)
val create :
  return_continuation:Continuation.t ->
  return_ty:Lcnf.ty ->
  exn_handler:Continuation.t ->
  alloc_region:Variable.t ->
  recursive_group:(Lcnf.Name.Set.t * Coercion.t) option ->
  decl:Lcnf.decl option ->
  dbg:Debuginfo.t ->
  t

(** The environment for code that returns to the given continuation, which takes
    a value of the given type. *)
val with_return : t -> Continuation.t -> Lcnf.ty -> t

(** The environment for the code of the given declaration, at the given
    location. The return type becomes the result type of the declaration. *)
val with_declaration : t -> Lcnf.decl -> dbg:Debuginfo.t -> t

(** Binds a variable of the LCNF code to a Flambda 2 simple. *)
val add_var : t -> Lcnf.binder -> Simple.t -> t

(** Raises {!Lcnf_error.Error} if the variable is not bound, as do the next
    three functions. *)
val find_var : t -> Lcnf.Var.t -> Simple.t * Lcnf.ty

(** The simple bound to a variable. *)
val simple_of_var : t -> Lcnf.Var.t -> Simple.t

(** The simple of an argument: that of its variable, or the erased value. *)
val simple_of_arg : Lcnf_acc.t -> t -> Lcnf.arg -> Simple.t

(** The simples of a list of arguments (see {!simple_of_arg}). *)
val simples_of_args : Lcnf_acc.t -> t -> Lcnf.arg list -> Simple.t list

(** Records that a variable is bound to a value built with the given
    constructor. *)
val with_known_ctor : t -> Lcnf.Var.t -> Lcnf_ctor.t -> t

(** The constructor of the block bound to a variable, if known. *)
val known_ctor : t -> Lcnf.Var.t -> Lcnf_ctor.t option

(** Binds a join point of the LCNF code to a continuation, with the join point's
    parameters. *)
val add_join_point : t -> Lcnf.Var.t -> Continuation.t -> Lcnf.binder list -> t

(** The continuation and parameters of a join point. *)
val find_join_point :
  t -> Lcnf.Var.t -> (Continuation.t * Lcnf.binder list) option

(** The continuation that the code returns to. *)
val return_continuation : t -> Continuation.t

(** The type of the value passed to {!return_continuation}. *)
val return_ty : t -> Lcnf.ty

(** The exception continuation. *)
val exn_continuation : t -> Exn_continuation.t

(** The region in which the code allocates. *)
val alloc_region : t -> Variable.t

(** The declarations being defined together with the current one, and the
    coercion to apply to references to their closures (which is how Flambda 2
    tracks recursive uses). *)
val recursive_group : t -> (Lcnf.Name.Set.t * Coercion.t) option

(** The declaration being translated. *)
val decl : t -> Lcnf.decl option

(** The debugging information of the declaration being translated. LCNF code has
    no finer locations. *)
val dbg : t -> Debuginfo.t
