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

(** The functions of Lean's kernel on [Lean.Level] and [Lean.Expr] that are
    called from Lean code. They cover cached data, equality, orderings and the
    operations on loose bound variables. They follow Lean's [kernel/expr.cpp],
    [expr_eq_fn.cpp], [instantiate.cpp], [abstract.cpp] and [level.cpp],
    together with [library/expr_lt.cpp] and [print.cpp].

    During a traversal, Lean decides which terms to cache from their reference
    counts. There are no reference counts here, so a term is cached by its
    stored hash and physical equality, once it is deep enough for sharing to
    matter. *)

include Lean_name
include Lean_level
include Lean_expr_core
include Lean_expr_eq
include Lean_expr_order
include Lean_expr_print
