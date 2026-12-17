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

(** The functions of Lean's kernel on [Lean.Level] and [Lean.Expr] that Lean
    code calls. [Lean_runtime] exports those named [lean_...]. *)

(** The types below are Lean's, constructor for constructor and field for
    field. The [data] and [hash] fields are Lean's computed fields, on which the
    functions below rely, so names, levels and terms are private. OxCaml code
    makes names and terms with the functions below, which compute those fields;
    only compiled Lean code makes levels. *)

type name = private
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

type level = private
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

type literal =
  | Nat_val of Lean_nat.nat
  | Str_val of string
  | Byte_array_val of Lean_sarray.Byte_array.t

type substring =
  { str : string;
    start : Lean_nat.nat;
    stop : Lean_nat.nat
  }

type preresolved =
  | Namespace of name
  | Decl of name * string list

(* Lean's [SourceInfo]. *)
type source_info =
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

type syntax =
  | Missing
  | Node of source_info * name * Lean_array.t
  | Atom of source_info * string
  | Ident of source_info * substring * name * preresolved list

type data_value =
  | Of_string of string
  | Of_bool of int#
  | Of_name of name
  | Of_nat of Lean_nat.nat
  | Of_int of Lean_nat.lean_int
  | Of_syntax of syntax

type kvmap = (name * data_value) list

type expr = private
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

val anonymous : name

val mk_str : name -> String.t -> name

val mk_num : name -> Lean_nat.nat -> name

(** Whether two names are equal. Their hashes are compared first, as in Lean. *)
val name_eq : name -> name -> bool

val lean_level_mk_data : int64_u -> Lean_nat.nat -> int# -> int# -> int64_u

val lean_level_eq : level -> level -> int#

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

val lean_expr_lower_loose_bvars :
  expr -> Lean_nat.nat -> Lean_nat.nat -> expr

val lean_expr_instantiate1 : expr -> expr -> expr

val lean_expr_instantiate : expr -> Lean_array.t -> expr

val lean_expr_instantiate_rev : expr -> Lean_array.t -> expr

val lean_expr_instantiate_range :
  expr -> Lean_nat.nat -> Lean_nat.nat -> Lean_array.t -> expr

val lean_expr_instantiate_rev_range :
  expr -> Lean_nat.nat -> Lean_nat.nat -> Lean_array.t -> expr

val lean_expr_abstract : expr -> Lean_array.t -> expr

val lean_expr_abstract_range : expr -> Lean_nat.nat -> Lean_array.t -> expr

val lean_expr_eqv : expr -> expr -> int#

val lean_expr_equal : expr -> expr -> int#

val lean_expr_eqv_budgeted : expr -> expr -> nativeint_u -> int#

val lean_expr_equal_budgeted : expr -> expr -> nativeint_u -> int#

val lean_expr_quick_lt : expr -> expr -> int#

val lean_expr_lt : expr -> expr -> int#

val lean_expr_dbg_to_string : expr -> string
