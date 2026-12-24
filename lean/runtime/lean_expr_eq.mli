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

(*= OxCaml-Written-By: ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Equality of Lean's terms, with and without a budget, and the comparisons of
    byte arrays and syntax that it shares with the orderings. *)

(** A Lean [Bool]: see [Lean_prim.lean_bool]. *)
type lean_bool := Lean_prim.lean_bool

(** The lexicographic order on byte arrays. *)
val byte_arrays_compare :
  Lean_sarray.Byte_array.t -> Lean_sarray.Byte_array.t -> int

(** A total order on syntax whose equivalence is Lean's [Syntax.structEq], which
    ignores source positions. The order is as follows:
    - [missing];
    - nodes, by kind, number of arguments and arguments;
    - atoms, by their text;
    - identifiers, by their raw text, name and resolutions. *)
val syntaxes_compare : Lean_expr_core.syntax -> Lean_expr_core.syntax -> int

(** Whether two terms are equal up to the names and kinds of binders. *)
val expr_eqv : Lean_expr_core.expr -> Lean_expr_core.expr -> bool

(** Whether two terms are equal up to the names and kinds of binders:
    [Expr.eqv]. *)
val lean_expr_eqv : Lean_expr_core.expr -> Lean_expr_core.expr -> lean_bool

(** Whether two terms are equal, including the names and kinds of binders:
    [Expr.equal]. *)
val lean_expr_equal : Lean_expr_core.expr -> Lean_expr_core.expr -> lean_bool

(** As [lean_expr_eqv], but the comparison stops once it has exhausted the
    budget: [Expr.eqvBudgeted]. The result is an [LBool]: 0 for false, 1 for
    true and 2 if undecided. Lean decides which subterms to cache from their
    reference counts, whereas this function uses their depth. The result can
    therefore be undecided where Lean's is not, and vice versa. *)
val lean_expr_eqv_budgeted :
  Lean_expr_core.expr -> Lean_expr_core.expr -> nativeint_u -> int#

(** As [lean_expr_equal], with a budget as for [lean_expr_eqv_budgeted]:
    [Expr.equalBudgeted]. *)
val lean_expr_equal_budgeted :
  Lean_expr_core.expr -> Lean_expr_core.expr -> nativeint_u -> int#
