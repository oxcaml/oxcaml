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

(** Lean's [Name]. [hash] is the hash that Lean caches. *)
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

(** Lean's [Level]. [data] holds the hash in its low 32 bits, whether the level
    has metavariables in bit 32 and parameters in bit 33, and the depth from bit
    40. *)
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

(** Lean's [Literal]. *)
type literal =
  | Nat_val of Lean_nat.nat
  | Str_val of string
  | Byte_array_val of Lean_sarray.Byte_array.t

(** Lean's [Substring.Raw]: a string and two byte positions in it. *)
type substring =
  { str : string;
    start : Lean_nat.nat;
    stop : Lean_nat.nat
  }

(** Lean's [Syntax.Preresolved]. *)
type preresolved =
  | Namespace of name
  | Decl of name * string list

(** Lean's [SourceInfo]. [canonical] is a [Bool]. *)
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

(** Lean's [Syntax]. The arguments of a node are an array of syntax. *)
type syntax =
  | Missing
  | Node of source_info * name * Lean_array.t
  | Atom of source_info * string
  | Ident of source_info * substring * name * preresolved list

(** Lean's [DataValue]: a value of metadata. [Of_bool] holds a [Bool]. *)
type data_value =
  | Of_string of string
  | Of_bool of int#
  | Of_name of name
  | Of_nat of Lean_nat.nat
  | Of_int of Lean_nat.lean_int
  | Of_syntax of syntax

(** Lean's [KVMap] (an [MData]), represented by its list of entries. *)
type kvmap = (name * data_value) list

(** Lean's [Expr]. [data] holds the hash in its low 32 bits, then an approximate
    depth capped at 255 in eight bits, four flags (whether the term has free
    variables, expression metavariables, level metavariables and level
    parameters) and, from bit 44, the loose bound variable range. [info] is a
    [BinderInfo] and [nondep] a [Bool]. *)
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

(** The empty name: [Name.anonymous]. *)
val anonymous : name

(** A name with a string component appended, and its hash: [Name.str]. *)
val mk_str : name -> String.t -> name

(** A name with a numeric component appended, and its hash: [Name.num]. *)
val mk_num : name -> Lean_nat.nat -> name

(** Whether two names are equal. Their hashes are compared first, as in Lean. *)
val name_eq : name -> name -> bool

(** The cached data of a level, from its hash, depth and whether it has
    metavariables and parameters: [Level.mkData]. A depth of 2^24 or more is an
    internal panic. *)
val lean_level_mk_data : int64_u -> Lean_nat.nat -> int# -> int# -> int64_u

(** Whether two levels are equal, their hashes compared first: [Level.beq]. *)
val lean_level_eq : level -> level -> int#

(** The cached data of a term: the computed field [Expr.data]. *)
val lean_expr_data : expr -> int64_u

(** The cached data of a term, from its hash, loose bound variable range,
    approximate depth (capped at 255) and four flags: [Expr.mkData]. A range of
    2^20 or more is an internal panic. *)
val lean_expr_mk_data :
  int# -> Lean_nat.nat -> int# -> int# -> int# -> int# -> int# -> int64_u

(** The cached data of an application, from those of its function and argument:
    [Expr.mkAppData]. *)
val lean_expr_mk_app_data : int64_u -> int64_u -> int64_u

(** A bound variable: [Expr.bvar]. An index of 2^20 - 1 or more is an internal
    panic. *)
val mk_bvar : Lean_nat.nat -> expr

(** A free variable with the given name: [Expr.fvar]. *)
val mk_fvar : name -> expr

(** An application of a function to an argument: [Expr.app]. *)
val mk_app : expr -> expr -> expr

(** A term with metadata: [Expr.mdata]. *)
val mk_mdata : kvmap -> expr -> expr

(** Whether the loose bound variable of the given index occurs in a term:
    [Expr.hasLooseBVar]. *)
val lean_expr_has_loose_bvar : expr -> Lean_nat.nat -> int#

(** [lean_expr_lift_loose_bvars e s d] is [e] with its loose bound variables of
    index [s] or more lifted by [d]: [Expr.liftLooseBVars]. A lifted index of
    2^20 - 1 or more is an internal panic; as in Lean, [e] is left as it is if
    [d] is 2^63 or more. *)
val lean_expr_lift_loose_bvars : expr -> Lean_nat.nat -> Lean_nat.nat -> expr

(** [lean_expr_lower_loose_bvars e s d] is [e] with its loose bound variables of
    index [s] or more lowered by [d], and [e] itself if [s < d]:
    [Expr.lowerLooseBVars]. *)
val lean_expr_lower_loose_bvars :
  expr -> Lean_nat.nat -> Lean_nat.nat -> expr

(** A term with its loose bound variable 0 replaced by the given term, and its
    other loose bound variables lowered by one: [Expr.instantiate1]. *)
val lean_expr_instantiate1 : expr -> expr -> expr

(** A term with its loose bound variable [i] replaced by element [i] of the
    array, for each index [i] of the array, and its other loose bound variables
    lowered by the size of the array: [Expr.instantiate]. *)
val lean_expr_instantiate : expr -> Lean_array.t -> expr

(** As [lean_expr_instantiate] with the array reversed, so that loose bound
    variable 0 is replaced by its last element: [Expr.instantiateRev]. *)
val lean_expr_instantiate_rev : expr -> Lean_array.t -> expr

(** As [lean_expr_instantiate] with the elements of the array from a start index
    to a stop index (excluded): [Expr.instantiateRange]. An invalid range is an
    internal panic. *)
val lean_expr_instantiate_range :
  expr -> Lean_nat.nat -> Lean_nat.nat -> Lean_array.t -> expr

(** As [lean_expr_instantiate_range], with the range reversed:
    [Expr.instantiateRevRange]. *)
val lean_expr_instantiate_rev_range :
  expr -> Lean_nat.nat -> Lean_nat.nat -> Lean_array.t -> expr

(** A term with each free variable or metavariable that is an element of the
    array replaced by a bound variable, the last element by the innermost:
    [Expr.abstract]. *)
val lean_expr_abstract : expr -> Lean_array.t -> expr

(** As [lean_expr_abstract] with only the first [n] elements of the array, or
    all of them if there are fewer: [Expr.abstractRange]. *)
val lean_expr_abstract_range : expr -> Lean_nat.nat -> Lean_array.t -> expr

(** Whether two terms are equal up to the names and kinds of binders:
    [Expr.eqv]. *)
val lean_expr_eqv : expr -> expr -> int#

(** Whether two terms are equal, the names and kinds of binders included:
    [Expr.equal]. *)
val lean_expr_equal : expr -> expr -> int#

(** As [lean_expr_eqv], giving up once the comparison has used up the budget:
    [Expr.eqvBudgeted]. The result is an [LBool]: 0 for false, 1 for true, 2 if
    undecided. Subterms are cached by depth where Lean uses reference counts, so
    the result can be undecided where Lean's is not, or the reverse. *)
val lean_expr_eqv_budgeted : expr -> expr -> nativeint_u -> int#

(** As [lean_expr_equal], with a budget as for [lean_expr_eqv_budgeted]:
    [Expr.equalBudgeted]. *)
val lean_expr_equal_budgeted : expr -> expr -> nativeint_u -> int#

(** A total order on terms that compares their hashes first: [Expr.quickLt].
    Unlike Lean's, it orders the integers and syntax in metadata. *)
val lean_expr_quick_lt : expr -> expr -> int#

(** A total order on terms by structure: [Expr.lt]. Unlike Lean's, it orders the
    integers and syntax in metadata. *)
val lean_expr_lt : expr -> expr -> int#

(** A term printed for debugging: [Expr.dbgToString]. *)
val lean_expr_dbg_to_string : expr -> string
