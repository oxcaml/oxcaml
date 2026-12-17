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

(** Construction of the Flambda terms that the translation is made of. *)

module RE = Flambda2_simplify.Rebuilt_expr

val are_rebuilding : Are_rebuilding_terms.t

(** {1 Constants} *)

val zero_of_ty : Lcnf_globals.t -> Lcnf.ty -> Simple.t

(** Returns [None] for byte arrays and for natural numbers that do not fit in an
    immediate: those are made by the runtime. *)
val literal : Lcnf_globals.t -> Lcnf.lit -> Simple.t option

(** {1 Bindings} *)

val create_let :
  Lcnf_globals.t -> Bound_pattern.t -> Flambda.Named.t -> body:RE.t -> RE.t

(** Binds the result of a primitive to a fresh variable of the given name, which
    [body] receives. *)
val bind_prim :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  string ->
  Flambda_primitive.t ->
  body:(Simple.t -> RE.t) ->
  RE.t

val create_static_let :
  Lcnf_globals.t ->
  Bound_static.Pattern.t list ->
  Flambda.Static_const_or_code.t list ->
  body:RE.t ->
  RE.t

(** An immutable block of values with tag 0. *)
val static_block : Simple.t list -> Flambda.Static_const_or_code.t

(** {1 Continuations} *)

val apply_cont : Continuation.t -> Simple.t list -> RE.t

(** Defines a continuation that is not recursive. *)
val let_cont :
  Continuation.t -> Bound_parameter.t list -> handler:RE.t -> body:RE.t -> RE.t

val fresh_param :
  string -> Flambda_kind.With_subkind.t -> Variable.t * Bound_parameter.t

(** Binds parameters to fresh variables. Parameters of type [Void] are not
    passed (see {!Lcnf_types.param_arity}): they are bound to the immediate 0.
*)
val bind_params :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  Lcnf.binder list ->
  Lcnf_env.t * Bound_parameter.t list

(** {1 Scalars and blocks} *)

val heap : Lcnf_env.t -> Alloc_mode.For_allocations.t

(** Lean's [box]: small unsigned integers are tagged; other scalars use the
    OxCaml boxed representations. *)
val bind_boxed :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  Lcnf.ty ->
  Simple.t ->
  body:(Simple.t -> RE.t) ->
  RE.t

(** Lean's [unbox], to the given type. *)
val bind_unboxed :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  Lcnf.ty ->
  Simple.t ->
  body:(Simple.t -> RE.t) ->
  RE.t

(** Loads a pointer field. [ctor] is the constructor of the block, if known; it
    is always known for blocks with unboxed fields. *)
val block_load :
  Lcnf_globals.t ->
  ?ctor:Lcnf_ctor.t ->
  field:int ->
  Simple.t ->
  Flambda_primitive.t

(** Loads an element of a unit's array of closed terms. *)
val cell_load : Lcnf_globals.t -> index:int -> Simple.t -> Flambda_primitive.t

(** Sets an element of a unit's array of closed terms, atomically, if it is
    [unset]. *)
val cell_store_if_unset :
  Lcnf_globals.t ->
  index:int ->
  Simple.t ->
  unset:Simple.t ->
  Simple.t ->
  Flambda_primitive.t

(** Loads an unboxed field of a constructor, which must have some. *)
val unboxed_load :
  Lcnf_globals.t ->
  Lcnf_ctor.t ->
  field:int ->
  ty:Lcnf.ty ->
  Simple.t ->
  Flambda_primitive.t option

(** {1 Locations} *)

(** The location of a declaration, in a scope named after it, so that backtraces
    and inlined frames name the Lean declaration. *)
val decl_debuginfo : Lcnf_globals.t -> Lcnf.decl -> Debuginfo.t
