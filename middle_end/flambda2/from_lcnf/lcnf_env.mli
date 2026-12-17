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

(** What is in scope at a point of the code being translated. *)

type t = private
  { vars : (Simple.t * Lcnf.ty) Numbers.Int.Map.t;
    ctors : Lcnf_ctor.t Numbers.Int.Map.t;
        (** Variables known to hold a block made by a given constructor. An
            entry is not removed when its variable is bound again: it relies on
            each variable being bound once, as {!Lcnf.read_file} checks. *)
    join_points : (Continuation.t * Lcnf.binder list) Numbers.Int.Map.t;
        (** With their parameters. *)
    return_continuation : Continuation.t;
    return_ty : Lcnf.ty;  (** What [return_continuation] takes. *)
    exn_continuation : Exn_continuation.t;
    alloc_region : Variable.t;
    recursive_group : (string list * Coercion.t) option;
        (** The declarations being defined together with the current one, and
            the coercion to apply to references to their closures (which is how
            Flambda 2 tracks recursive uses). *)
    decl : Lcnf.decl option;  (** The declaration being translated. *)
    dbg : Debuginfo.t
        (** That of the declaration being translated: LCNF code has no finer
            locations. *)
  }

val create :
  return_continuation:Continuation.t ->
  return_ty:Lcnf.ty ->
  exn_handler:Continuation.t ->
  alloc_region:Variable.t ->
  recursive_group:(string list * Coercion.t) option ->
  decl:Lcnf.decl option ->
  dbg:Debuginfo.t ->
  t

(** For code that returns to the given continuation, which takes the given type.
*)
val with_return : t -> Continuation.t -> Lcnf.ty -> t

(** For the code of the given declaration, at the given location, which returns
    its type. *)
val with_declaration : t -> Lcnf.decl -> dbg:Debuginfo.t -> t

val add_var : t -> Lcnf.binder -> Simple.t -> t

(** Fails with {!Lcnf.Error} for a variable that is not bound, as the functions
    below do. *)
val find_var : t -> Lcnf.var -> Simple.t * Lcnf.ty

val simple_of_var : t -> Lcnf.var -> Simple.t

val simple_of_arg : Lcnf_globals.t -> t -> Lcnf.arg -> Simple.t

val simples_of_args : Lcnf_globals.t -> t -> Lcnf.arg list -> Simple.t list

(** Notes that a variable holds a value made by the given constructor. *)
val with_known_ctor : t -> Lcnf.var -> Lcnf_ctor.t -> t

(** The constructor of the block that a variable holds, if known. *)
val known_ctor : t -> Lcnf.var -> Lcnf_ctor.t option

val add_join_point : t -> Lcnf.var -> Continuation.t -> Lcnf.binder list -> t

val find_join_point :
  t -> Lcnf.var -> (Continuation.t * Lcnf.binder list) option
