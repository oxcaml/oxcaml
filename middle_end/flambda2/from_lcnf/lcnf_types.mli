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

(** The representation of Lean's types of values: kinds, arities and which
    parameters are passed. *)

(** [Void] has the kind of a value. It is the type of some results and local
    variables, and of parameters that are not passed (see {!param_arity}). *)
val kind_of_ty : Lcnf.ty -> Flambda_kind.With_subkind.t

(** The arity of a result of the given type: a single value. *)
val result_arity : Lcnf.ty -> [`Complex] Flambda_arity.t

(** The arity of a declaration's parameters. Parameters of type [Void] (such as
    the "world" of [IO] actions) are nullary unboxed products: they have no
    runtime representation, but still count as parameters. *)
val param_arity : Lcnf.binder list -> [`Complex] Flambda_arity.t

(** The arity of the parameters of a function that computes a closed term. A
    function has at least one parameter, so such a function takes one parameter
    of type [Void]. *)
val closed_term_param_arity : [`Complex] Flambda_arity.t

(** Drops the arguments that correspond to [Void] parameters. The lists have the
    same length. *)
val non_void_args : Lcnf.binder list -> 'a list -> 'a list

(** Whether a parameter of this type is passed to functions that are not
    compiled from Lean code. As in Lean's C backend, [Void] and erased
    parameters are not. *)
val is_passed_to_extern : Lcnf.ty -> bool

(** The parameters of an extern declaration that are passed, and the
    corresponding arguments. The lists have the same length. *)
val extern_params_and_args :
  Lcnf.binder list -> 'a list -> Lcnf.binder list * 'a list

(** The arity with which the arguments of a C function are passed.
    [c_param_arity params] takes the parameters that are passed (see
    {!extern_params_and_args}). The result is [param_arity params], except on
    macOS for arm64. On that system an argument on the stack occupies as many
    bytes as its C type has, where other systems give it eight bytes. A [UInt8],
    [UInt16] or [UInt32] argument on the stack therefore has the kind of an
    integer of its width. The integer arguments on the stack are those after the
    eighth integer argument.

    A [UInt8], [UInt16] or [UInt32] argument in a register is a naked immediate
    on every system. The convention of macOS for arm64 requires the caller to
    extend an argument of 8 or 16 bits to 32 bits. The naked immediate is
    zero-extended, and a conversion to the kind of a narrower integer
    sign-extends. *)
val c_param_arity : Lcnf.binder list -> [`Complex] Flambda_arity.t

(** Whether a runtime function can be used as a closure by Lean code, which
    passes every parameter of the Lean declaration. *)
val is_closure_compatible : Lcnf.decl -> bool

(** How a scalar is stored in a constructor. *)
val flat_suffix_element : Lcnf.ty -> Flambda_kind.Flat_suffix_element.t

(** The mask of the bits of a small unsigned integer, for the types that have
    fewer bits than a naked immediate. *)
val narrow_mask : Lcnf.ty -> int option

(** The value of a [Nat] literal, given by its decimal digits, if the number is
    represented as a tagged immediate. A larger number is created by the
    runtime. *)
val small_nat : string -> int option
