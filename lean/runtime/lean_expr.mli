(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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
    called from Lean code. Those named [lean_...] are exported by
    [Lean_runtime]. *)

(** The types below match Lean's, constructor for constructor and field for
    field. The [data] and [hash] fields are Lean's computed fields. The
    functions below rely on these fields, so names, levels and terms are private
    types. OxCaml code creates names and terms with the functions below, which
    compute those fields. Levels are only created by compiled Lean code. The
    types and functions are documented in [Lean_name], [Lean_level],
    [Lean_expr_core], [Lean_expr_eq], [Lean_expr_order] and [Lean_expr_print],
    which define them. *)

type name = Lean_name.name = private
  | Anonymous
  | Str of
      { prefix : name;
        string : string;
        hash : int64_u
      }
  | Num of
      { prefix : name;
        number : Lean_nat.nat;
        hash : int64_u
      }

type level = Lean_level.level = private
  | Zero
  | Succ of
      { level : level;
        data : int64_u
      }
  | Max of
      { lhs : level;
        rhs : level;
        data : int64_u
      }
  | Imax of
      { lhs : level;
        rhs : level;
        data : int64_u
      }
  | Param of
      { name : name;
        data : int64_u
      }
  | Level_mvar of
      { name : name;
        data : int64_u
      }

type literal = Lean_expr_core.literal =
  | Nat_val of Lean_nat.nat
  | Str_val of string
  | Byte_array_val of Lean_sarray.Byte_array.t

type substring = Lean_expr_core.substring =
  { str : string;
    start : Lean_nat.nat;
    stop : Lean_nat.nat
  }

type preresolved = Lean_expr_core.preresolved =
  | Namespace of name
  | Decl of name * string list

type source_info = Lean_expr_core.source_info =
  | No_info
  | Original of
      { leading : substring;
        pos : Lean_nat.nat;
        trailing : substring;
        end_pos : Lean_nat.nat
      }
  | Synthetic of
      { pos : Lean_nat.nat;
        end_pos : Lean_nat.nat;
        canonical : int#
      }

type syntax = Lean_expr_core.syntax =
  | Missing
  | Node of source_info * name * Lean_array.t
  | Atom of source_info * string
  | Ident of source_info * substring * name * preresolved list

type data_value = Lean_expr_core.data_value =
  | Of_string of string
  | Of_bool of int#
  | Of_name of name
  | Of_nat of Lean_nat.nat
  | Of_int of Lean_nat.lean_int
  | Of_syntax of syntax

type kvmap = (name * data_value) list

type expr = Lean_expr_core.expr = private
  | Bvar of
      { idx : Lean_nat.nat;
        data : int64_u
      }
  | Fvar of
      { name : name;
        data : int64_u
      }
  | Mvar of
      { name : name;
        data : int64_u
      }
  | Sort of
      { level : level;
        data : int64_u
      }
  | Const of
      { name : name;
        levels : level list;
        data : int64_u
      }
  | App of
      { fn : expr;
        arg : expr;
        data : int64_u
      }
  | Lam of
      { name : name;
        ty : expr;
        body : expr;
        data : int64_u;
        info : int#
      }
  | Forall of
      { name : name;
        ty : expr;
        body : expr;
        data : int64_u;
        info : int#
      }
  | Let of
      { name : name;
        ty : expr;
        value : expr;
        body : expr;
        data : int64_u;
        nondep : int#
      }
  | Lit of
      { literal : literal;
        data : int64_u
      }
  | Mdata of
      { mdata : kvmap;
        expr : expr;
        data : int64_u
      }
  | Proj of
      { struct_name : name;
        idx : Lean_nat.nat;
        expr : expr;
        data : int64_u
      }

type find_step = Lean_expr_core.find_step =
  | Found
  | Visit
  | Done

(** {2 Names} *)

val anonymous : name

val mk_str : name -> String.t -> name

val mk_num : name -> Lean_nat.nat -> name

val name_eq : name -> name -> bool

(** {2 Levels} *)

val lean_level_mk_data : int64_u -> Lean_nat.nat -> int# -> int# -> int64_u

val lean_level_eq : level -> level -> int#

(** {2 Terms} *)

val lean_expr_data : expr -> int64_u

val lean_expr_mk_data :
  int# -> Lean_nat.nat -> int# -> int# -> int# -> int# -> int# -> int64_u

val lean_expr_mk_app_data : int64_u -> int64_u -> int64_u

val mk_bvar : Lean_nat.nat -> expr

val mk_fvar : name -> expr

val mk_app : expr -> expr -> expr

val mk_mdata : kvmap -> expr -> expr

val lean_expr_has_loose_bvar : expr -> Lean_nat.nat -> int#

val lean_expr_lift_loose_bvars : expr -> Lean_nat.nat -> Lean_nat.nat -> expr

val lean_expr_lower_loose_bvars : expr -> Lean_nat.nat -> Lean_nat.nat -> expr

val lean_expr_instantiate1 : expr -> expr -> expr

val lean_expr_instantiate : expr -> Lean_array.t -> expr

val lean_expr_instantiate_rev : expr -> Lean_array.t -> expr

val lean_expr_instantiate_range :
  expr -> Lean_nat.nat -> Lean_nat.nat -> Lean_array.t -> expr

val lean_expr_instantiate_rev_range :
  expr -> Lean_nat.nat -> Lean_nat.nat -> Lean_array.t -> expr

val lean_expr_abstract : expr -> Lean_array.t -> expr

val lean_expr_abstract_range : expr -> Lean_nat.nat -> Lean_array.t -> expr

val lean_replace_expr : (expr -> expr option) -> expr -> expr

val lean_find_expr : (expr -> bool) -> expr -> expr option

val lean_find_ext_expr : (expr -> find_step) -> expr -> expr option

val lean_expr_instantiate_level_params : expr -> name list -> level list -> expr

(** {2 Equality} *)

val lean_expr_eqv : expr -> expr -> int#

val lean_expr_equal : expr -> expr -> int#

val lean_expr_eqv_budgeted : expr -> expr -> nativeint_u -> int#

val lean_expr_equal_budgeted : expr -> expr -> nativeint_u -> int#

(** {2 Orderings} *)

val lean_expr_quick_lt : expr -> expr -> int#

val lean_expr_lt : expr -> expr -> int#

(** {2 Printing} *)

val dbg_to_string : expr -> panic:(string -> unit) -> string
