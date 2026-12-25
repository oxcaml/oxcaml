(******************************************************************************
 *                                   OxCaml                                   *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                             Apache License 2.0                             *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Parts of this file are derived from Lean 4, which is                       *
 * Copyright (c) Microsoft Corporation, Lean FRO, LLC, Amazon.com, Inc. or    *
 * its affiliates, and other contributors, and is released under the Apache   *
 * License, Version 2.0. Those parts have been modified.                      *
 *                                                                            *
 * Licensed under the Apache License, Version 2.0 (the "License"); you may    *
 * not use this file except in compliance with the License. You may obtain a  *
 * copy of the License in the file LICENSE in this directory, or at           *
 *                                                                            *
 *     http://www.apache.org/licenses/LICENSE-2.0                             *
 *                                                                            *
 * Unless required by applicable law or agreed to in writing, software        *
 * distributed under the License is distributed on an "AS IS" BASIS, WITHOUT  *
 * WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the   *
 * License for the specific language governing permissions and limitations    *
 * under the License.                                                         *
 ******************************************************************************)

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** The orderings of Lean's kernel on terms. *)

(** A Lean [Bool]: see [Lean_prim.lean_bool]. *)
type lean_bool := Lean_prim.lean_bool

(** An order on terms that compares their constructors, then their hashes and
    then their structure: [Expr.quickLt]. It is total up to [Expr.eqv]: two
    terms that differ only in the names and kinds of their binders are not
    ordered. Unlike Lean's order, it also orders the integers and syntax in
    metadata. *)
val lean_expr_quick_lt : Lean_expr_core.expr -> Lean_expr_core.expr -> lean_bool

(** An order on terms by structure: [Expr.lt]. It is total up to [Expr.eqv]: two
    terms that differ only in the names and kinds of their binders are not
    ordered. Unlike Lean's order, it also orders the integers and syntax in
    metadata. *)
val lean_expr_lt : Lean_expr_core.expr -> Lean_expr_core.expr -> lean_bool
