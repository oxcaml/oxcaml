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

(** The functions of Lean's kernel on [Lean.Level] and [Lean.Expr] that are
    called from Lean code. Those named [lean_...] are exported by
    [Lean_runtime]. *)

(** The types below match Lean's, constructor for constructor and field for
    field. The [data] and [hash] fields are Lean's computed fields. The
    functions below rely on these fields, so names, levels and terms are private
    types. OxCaml code creates names and terms with the functions below, which
    compute those fields. This interface has no function that creates a level:
    levels are created by compiled Lean code and by
    [lean_expr_instantiate_level_params]. The types and functions are those of
    [Lean_name], [Lean_level], [Lean_expr_core], [Lean_expr_eq],
    [Lean_expr_order] and [Lean_expr_print]. Each has here the comment of its
    definition. *)

(** A Lean [Bool]: see [Lean_prim.lean_bool]. *)
type lean_bool := Lean_prim.lean_bool

(** Lean's [Name]: see [Lean_name.name]. [hash] is the hash that Lean caches.
    The type is private: OxCaml code creates a name with [anonymous], [mk_str]
    and [mk_num], which compute the hash. *)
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

(** Lean's [Level]: see [Lean_level.level], which describes the bits of [data].
    The type is private, and this interface has no function that makes a level
    from its parts. *)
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

(** Lean's [Literal]: see [Lean_expr_core.literal]. *)
type literal = Lean_expr_core.literal =
  | Nat_val of Lean_nat.nat
  | Str_val of string
  | Byte_array_val of Lean_sarray.Byte_array.t

(** Lean's [Substring.Raw], a string and two byte positions in it: see
    [Lean_expr_core.substring]. *)
type substring = Lean_expr_core.substring =
  { str : string;
    start : Lean_nat.nat;
    stop : Lean_nat.nat
  }

(** Lean's [Syntax.Preresolved]: see [Lean_expr_core.preresolved]. *)
type preresolved = Lean_expr_core.preresolved =
  | Namespace of name
  | Decl of name * string list

(** Lean's [SourceInfo]: see [Lean_expr_core.source_info]. [canonical] is a
    [Bool]. *)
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
        canonical : lean_bool
      }

(** Lean's [Syntax]: see [Lean_expr_core.syntax]. The arguments of a node are an
    array of syntax. *)
type syntax = Lean_expr_core.syntax =
  | Missing
  | Node of source_info * name * Lean_array.t
  | Atom of source_info * string
  | Ident of source_info * substring * name * preresolved list

(** Lean's [DataValue], a metadata value: see [Lean_expr_core.data_value].
    [Of_bool] contains a [Bool]. *)
type data_value = Lean_expr_core.data_value =
  | Of_string of string
  | Of_bool of lean_bool
  | Of_name of name
  | Of_nat of Lean_nat.nat
  | Of_int of Lean_nat.lean_int
  | Of_syntax of syntax

(** Lean's [KVMap] (an [MData]), represented by its list of entries: see
    [Lean_expr_core.kvmap]. *)
type kvmap = (name * data_value) list

(** Lean's [Expr]: see [Lean_expr_core.expr], which describes the bits of
    [data]. [info] is a [BinderInfo] and [nondep] is a [Bool]. The type is
    private: OxCaml code creates a term with [mk_bvar], [mk_fvar], [mk_app] and
    [mk_mdata], which compute [data]. *)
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
        nondep : lean_bool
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

(** The step of a search, as returned by the function given to
    [lean_find_ext_expr]: Lean's [Expr.FindStep]. [Found] ends the search with
    the term. [Visit] continues the search in the subterms of the term, and
    [Done] continues it elsewhere. *)
type find_step = Lean_expr_core.find_step =
  | Found
  | Visit
  | Done

(** {2 Names} *)

(** The empty name: [Name.anonymous]. *)
val anonymous : name

(** A name with a string component appended, and its hash: [Name.str]. *)
val mk_str : name -> String.t -> name

(** A name with a numeric component appended, and its hash: [Name.num]. *)
val mk_num : name -> Lean_nat.nat -> name

(** Whether two names are equal. The hashes of two names that have the same
    constructor are compared before their components. *)
val name_eq : name -> name -> bool

(** {2 Levels} *)

(** The cached data of a level, computed from its hash, its depth and whether it
    has metavariables and parameters: [Level.mkData]. A depth of 2^24 or more
    causes an internal panic. *)
val lean_level_mk_data :
  int64_u -> Lean_nat.nat -> lean_bool -> lean_bool -> int64_u

(** Whether two levels are equal, comparing their hashes first: [Level.beq]. *)
val lean_level_eq : level -> level -> lean_bool

(** {2 Terms} *)

(** The cached data of a term: the computed field [Expr.data]. *)
val lean_expr_data : expr -> int64_u

(** The cached data of a term, computed from its hash, loose bound variable
    range, approximate depth (capped at 255) and four flags: [Expr.mkData]. The
    flags record, in this order, whether the term has free variables, expression
    metavariables, level metavariables and level parameters. A range of 2^20 or
    more causes an internal panic. *)
val lean_expr_mk_data :
  int# ->
  Lean_nat.nat ->
  int# ->
  lean_bool ->
  lean_bool ->
  lean_bool ->
  lean_bool ->
  int64_u

(** The cached data of an application, computed from those of its function and
    argument: [Expr.mkAppData]. *)
val lean_expr_mk_app_data : int64_u -> int64_u -> int64_u

(** A bound variable: [Expr.bvar]. An index of 2^20 - 1 or more causes an
    internal panic. *)
val mk_bvar : Lean_nat.nat -> expr

(** A free variable with the given name: [Expr.fvar]. *)
val mk_fvar : name -> expr

(** An application of a function to an argument: [Expr.app]. *)
val mk_app : expr -> expr -> expr

(** A term with metadata: [Expr.mdata]. *)
val mk_mdata : kvmap -> expr -> expr

(** Whether the loose bound variable of the given index occurs in a term:
    [Expr.hasLooseBVar]. *)
val lean_expr_has_loose_bvar : expr -> Lean_nat.nat -> lean_bool

(** [lean_expr_lift_loose_bvars e s d] is [e] with its loose bound variables of
    index [s] or more lifted by [d]: [Expr.liftLooseBVars]. A lifted index of
    2^20 - 1 or more causes an internal panic. As in Lean, [e] is returned
    unchanged if [d] is 2^63 or more. *)
val lean_expr_lift_loose_bvars : expr -> Lean_nat.nat -> Lean_nat.nat -> expr

(** [lean_expr_lower_loose_bvars e s d] is [e] with its loose bound variables of
    index [s] or more lowered by [d], or [e] itself if [s < d]:
    [Expr.lowerLooseBVars]. *)
val lean_expr_lower_loose_bvars : expr -> Lean_nat.nat -> Lean_nat.nat -> expr

(** A term with its loose bound variable 0 replaced by the given term, and its
    other loose bound variables lowered by one: [Expr.instantiate1]. *)
val lean_expr_instantiate1 : expr -> expr -> expr

(** A term with its loose bound variable [i] replaced by element [i] of the
    array, for each index [i] of the array, and its other loose bound variables
    lowered by the size of the array: [Expr.instantiate]. *)
val lean_expr_instantiate : expr -> Lean_array.t -> expr

(** As [lean_expr_instantiate] with the array reversed, so that loose bound
    variable 0 is replaced by the last element of the array:
    [Expr.instantiateRev]. *)
val lean_expr_instantiate_rev : expr -> Lean_array.t -> expr

(** As [lean_expr_instantiate], using the elements of the array from a start
    index up to an exclusive stop index: [Expr.instantiateRange]. An invalid
    range causes an internal panic. *)
val lean_expr_instantiate_range :
  expr -> Lean_nat.nat -> Lean_nat.nat -> Lean_array.t -> expr

(** As [lean_expr_instantiate_range], with the range reversed:
    [Expr.instantiateRevRange]. *)
val lean_expr_instantiate_rev_range :
  expr -> Lean_nat.nat -> Lean_nat.nat -> Lean_array.t -> expr

(** A term with each free variable or metavariable that is an element of the
    array replaced by a bound variable: [Expr.abstract]. The last element of the
    array becomes the innermost bound variable. An element that is neither a
    free variable nor a metavariable replaces nothing, and keeps its place in
    the numbering. *)
val lean_expr_abstract : expr -> Lean_array.t -> expr

(** As [lean_expr_abstract], using only the given number of leading elements of
    the array, or all of them if there are fewer: [Expr.abstractRange]. *)
val lean_expr_abstract_range : expr -> Lean_nat.nat -> Lean_array.t -> expr

(** A term with each subterm replaced by the result of the function for it,
    where that result is not [None]: [Expr.replace]. A term is visited before
    its subterms, and the subterms of a replaced term are not visited. A shared
    subterm that is too shallow for the traversal to record it is visited at
    each occurrence that the traversal reaches. A deeper one is visited again,
    with its subterms, only if its entry has been dropped from the cache, which
    keeps eight entries for each hash (see [Lean_expr_core.Cache]). *)
val lean_replace_expr : (expr -> expr option) -> expr -> expr

(** The first subterm that satisfies the predicate, if there is one:
    [Expr.find?]. A term is tested before its subterms, which are searched from
    left to right. *)
val lean_find_expr : (expr -> bool) -> expr -> expr option

(** The first subterm for which the function returns [Found], if there is one:
    [Expr.findExt?]. The order is that of [lean_find_expr]. The function is not
    applied to the partial applications of an application, such as [f a] in
    [f a b]. *)
val lean_find_ext_expr : (expr -> find_step) -> expr -> expr option

(** A term with each level parameter whose name is in the list of names replaced
    by the level at the same position in the list of levels: the primitive of
    [Expr.instantiateLevelParams], which Lean calls only if neither list is
    empty. If one list is longer than the other, its extra elements are ignored.
    As in Lean, each [max] and [imax] that has a parameter is simplified, even
    if no parameter in it was replaced (see
    [Lean_level.level_instantiate_params]). *)
val lean_expr_instantiate_level_params : expr -> name list -> level list -> expr

(** {2 Equality} *)

(** Whether two terms are equal up to the names and kinds of binders:
    [Expr.eqv]. *)
val lean_expr_eqv : expr -> expr -> lean_bool

(** Whether two terms are equal, including the names and kinds of binders:
    [Expr.equal]. *)
val lean_expr_equal : expr -> expr -> lean_bool

(** As [lean_expr_eqv], but the comparison stops once it has exhausted the
    budget: [Expr.eqvBudgeted]. The result is an [LBool]: 0 for false, 1 for
    true and 2 if undecided. Lean decides which subterms to cache from their
    reference counts, whereas this function uses their depth. The result can
    therefore be undecided where Lean's is not, and vice versa. *)
val lean_expr_eqv_budgeted : expr -> expr -> nativeint_u -> int#

(** As [lean_expr_equal], with a budget as for [lean_expr_eqv_budgeted]:
    [Expr.equalBudgeted]. *)
val lean_expr_equal_budgeted : expr -> expr -> nativeint_u -> int#

(** {2 Orderings} *)

(** An order on terms that compares their constructors, then their hashes and
    then their structure: [Expr.quickLt]. It is total up to [Expr.eqv]: two
    terms that differ only in the names and kinds of their binders are not
    ordered. Unlike Lean's order, it also orders the integers and syntax in
    metadata. *)
val lean_expr_quick_lt : expr -> expr -> lean_bool

(** An order on terms by structure: [Expr.lt]. It is total up to [Expr.eqv]: two
    terms that differ only in the names and kinds of their binders are not
    ordered. Unlike Lean's order, it also orders the integers and syntax in
    metadata. *)
val lean_expr_lt : expr -> expr -> lean_bool

(** {2 Printing} *)

(** A string representation of a term, for debugging: [Expr.dbgToString].
    [panic] is called with the message of each panic that Lean reports while it
    prints the term. *)
val dbg_to_string : expr -> panic:(string -> unit) -> string
