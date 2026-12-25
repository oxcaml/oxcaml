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

(** Construction of the Flambda terms emitted by the translator. *)

(** The translator creates terms for Simplify to rebuild. *)
val are_rebuilding : Are_rebuilding_terms.t

(** {1 Constants} *)

(** Zero of the given type: the tagged immediate 0 for values and a naked zero
    for scalars. Failing code returns this in place of a result. *)
val zero_of_ty : Lcnf_globals.t -> Lcnf.ty -> Simple.t

(** Returns [None] for byte arrays and for natural numbers that do not fit in a
    tagged immediate. These are created by the runtime. *)
val literal : Lcnf_acc.t -> Lcnf_globals.t -> Lcnf.lit -> Simple.t option

(** {1 Bindings} *)

(** Binds the pattern to the result of the defining expression. *)
val create_let :
  Lcnf_globals.t ->
  Bound_pattern.t ->
  Flambda.Named.t ->
  body:Flambda2_simplify.Rebuilt_expr.t ->
  Flambda2_simplify.Rebuilt_expr.t

(** Binds the result of a primitive to a fresh variable of the given name, which
    [body] receives. *)
val bind_prim :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  string ->
  Flambda_primitive.t ->
  body:(Simple.t -> Flambda2_simplify.Rebuilt_expr.t) ->
  Flambda2_simplify.Rebuilt_expr.t

(** Defines static constants and code, bound to the given symbols and code
    identifiers. *)
val create_static_let :
  Lcnf_globals.t ->
  Bound_static.Pattern.t list ->
  Flambda.Static_const_or_code.t list ->
  body:Flambda2_simplify.Rebuilt_expr.t ->
  Flambda2_simplify.Rebuilt_expr.t

(** An immutable block of values with tag 0. [dbg] is the debugging information
    of each field. *)
val static_block :
  dbg:Debuginfo.t -> Simple.t list -> Flambda.Static_const_or_code.t

(** {1 Continuations} *)

(** Jumps to the continuation with the given arguments. *)
val apply_cont :
  Lcnf_env.t ->
  Continuation.t ->
  Simple.t list ->
  Flambda2_simplify.Rebuilt_expr.t

(** Defines a non-recursive continuation. *)
val let_cont :
  Continuation.t ->
  Bound_parameter.t list ->
  handler:Flambda2_simplify.Rebuilt_expr.t ->
  body:Flambda2_simplify.Rebuilt_expr.t ->
  Flambda2_simplify.Rebuilt_expr.t

(** A fresh variable of the given name and kind, bound as a parameter. *)
val fresh_param :
  string -> Flambda_kind.With_subkind.t -> Variable.t * Bound_parameter.t

(** Binds parameters to fresh variables. Parameters of type [Void] are not
    passed (see {!Lcnf_types.param_arity}), and are bound to the tagged
    immediate 0 instead. *)
val bind_params :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  Lcnf.binder list ->
  Lcnf_env.t * Bound_parameter.t list

(** {1 Scalars and blocks} *)

(** Allocation on the heap, in the region of the code being translated. *)
val heap : Lcnf_env.t -> Alloc_mode.For_allocations.t

(** Lean's [box]. Small unsigned integers are tagged, and other scalars use the
    OxCaml boxed representations. *)
val bind_boxed :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  Lcnf.ty ->
  Simple.t ->
  body:(Simple.t -> Flambda2_simplify.Rebuilt_expr.t) ->
  Flambda2_simplify.Rebuilt_expr.t

(** Lean's [unbox], to the given type. *)
val bind_unboxed :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  Lcnf.ty ->
  Simple.t ->
  body:(Simple.t -> Flambda2_simplify.Rebuilt_expr.t) ->
  Flambda2_simplify.Rebuilt_expr.t

(** Loads a pointer field. [ctor] is the constructor of the block, if known. It
    is always known for blocks with unboxed fields. *)
val block_load :
  Lcnf_globals.t ->
  ?ctor:Lcnf_ctor.t ->
  field:int ->
  Simple.t ->
  Flambda_primitive.t

(** Loads an element of a unit's array of closed terms. *)
val cell_load : Lcnf_globals.t -> index:int -> Simple.t -> Flambda_primitive.t

(** Atomically sets an element of a unit's array of closed terms if the element
    is [unset]. *)
val cell_store_if_unset :
  Lcnf_globals.t ->
  index:int ->
  Simple.t ->
  unset:Simple.t ->
  Simple.t ->
  Flambda_primitive.t

(** Loads an unboxed field of a constructor. Returns [None] if the constructor
    has no unboxed fields. *)
val unboxed_load :
  Lcnf_globals.t ->
  Lcnf_ctor.t ->
  field:int ->
  ty:Lcnf.ty ->
  Simple.t ->
  Flambda_primitive.t option
