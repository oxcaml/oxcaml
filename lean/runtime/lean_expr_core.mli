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

(** Lean's [Expr]: the cached data of terms, their constructors, and the
    traversals that replace, instantiate, abstract and search subterms. *)

(** A Lean [Bool]: see [Lean_prim.lean_bool]. *)
type lean_bool := Lean_prim.lean_bool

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
  | Namespace of Lean_name.name
  | Decl of Lean_name.name * string list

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
        canonical : lean_bool
      }

(** Lean's [Syntax]. The arguments of a node are an array of syntax. *)
type syntax =
  | Missing
  | Node of source_info * Lean_name.name * Lean_array.t
  | Atom of source_info * string
  | Ident of source_info * substring * Lean_name.name * preresolved list

(** Lean's [DataValue], a metadata value. [Of_bool] contains a [Bool]. *)
type data_value =
  | Of_string of string
  | Of_bool of lean_bool
  | Of_name of Lean_name.name
  | Of_nat of Lean_nat.nat
  | Of_int of Lean_nat.lean_int
  | Of_syntax of syntax

(** Lean's [KVMap] (an [MData]), represented by its list of entries. *)
type kvmap = (Lean_name.name * data_value) list

(** Lean's [Expr]. The low 32 bits of [data] contain the hash. The next eight
    bits contain an approximate depth, capped at 255. The next four bits are
    flags, which record whether the term has free variables, expression
    metavariables, level metavariables and level parameters. The loose bound
    variable range is stored from bit 44 upwards. [info] is a [BinderInfo] and
    [nondep] is a [Bool]. *)
type expr =
  | Bvar of
      { idx : Lean_nat.nat;
        data : int64_u
      }
  | Fvar of
      { name : Lean_name.name;
        data : int64_u
      }
  | Mvar of
      { name : Lean_name.name;
        data : int64_u
      }
  | Sort of
      { level : Lean_level.level;
        data : int64_u
      }
  | Const of
      { name : Lean_name.name;
        levels : Lean_level.level list;
        data : int64_u
      }
  | App of
      { fn : expr;
        arg : expr;
        data : int64_u
      }
  | Lam of
      { name : Lean_name.name;
        ty : expr;
        body : expr;
        data : int64_u;
        info : int#
      }
  | Forall of
      { name : Lean_name.name;
        ty : expr;
        body : expr;
        data : int64_u;
        info : int#
      }
  | Let of
      { name : Lean_name.name;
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
      { struct_name : Lean_name.name;
        idx : Lean_nat.nat;
        expr : expr;
        data : int64_u
      }

(** The cached data of a term: the computed field [Expr.data]. *)
val lean_expr_data : expr -> int64_u

(** The cached data of a term, computed from its hash, loose bound variable
    range, approximate depth (capped at 255) and four flags: [Expr.mkData]. A
    range of 2^20 or more causes an internal panic. *)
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
val mk_fvar : Lean_name.name -> expr

(** An application of a function to an argument: [Expr.app]. *)
val mk_app : expr -> expr -> expr

(** A term with metadata: [Expr.mdata]. *)
val mk_mdata : kvmap -> expr -> expr

(** The hash of a term, from its cached data. *)
val expr_hash : expr -> int

(** The constructor of a term, as a number, in the order of the constructors of
    [expr]. *)
val expr_kind : expr -> int

(** Information recorded about terms during a traversal. A term is identified by
    its physical identity and a number. Shallow terms are not recorded, since
    they are cheap to traverse again.

    Terms are found by their hash. Equal terms have the same hash, and so have
    terms that differ only in their metadata. Only the [per_key] most recent
    entries of a key are kept, so that a lookup takes constant time when a term
    has many subterms with the same hash. Lean does not record a subterm that is
    not shared. A term whose entry was dropped is traversed again if it is
    encountered again. A traversal can therefore take much longer than in Lean
    on a term that has, at several levels of nesting, more than [per_key]
    separate subterms with the same hash that each occur several times.

    A cache created with [~unrecorded:n] ignores the first [n] additions. A
    search uses this, since it records terms only to avoid visiting them again,
    and recording a term costs much more than visiting a small term again. *)
module Cache : sig
  (** A cache of values of type ['a]. Each value is recorded for a term and a
      number. A traversal whose result for a term depends on the binders around
      the term uses the number of those binders. The other traversals use 0. *)
  type 'a t

  (** An empty cache. With [~unrecorded:n], the first [n] calls of [add] record
      nothing, and [find] returns [None] until they have been made. *)
  val create : ?unrecorded:int -> unit -> 'a t

  (** Whether the term is deep enough to be recorded: its approximate depth is
      more than 2. [find] and [add] do not test this. The caller does, and does
      not use the cache for a shallower term. *)
  val is_cached : expr -> bool

  (** [find t e n] is the value recorded for the term [e] and the number [n], if
      there is one and its entry has not been dropped. Terms are compared by
      physical equality. *)
  val find : 'a t -> expr -> int -> 'a option

  (** [add t e n value] records [value] for the term [e] and the number [n]. It
      replaces the value recorded for them, if there is one. If more than eight
      entries then have the same key, which is computed from the hash of [e] and
      from [n], the oldest is dropped. *)
  val add : 'a t -> expr -> int -> 'a -> unit
end

(** The number of terms that a search visits before it starts to record them. *)
val unrecorded_by_search : int

(** Whether the loose bound variable of the given index occurs in a term:
    [Expr.hasLooseBVar]. *)
val lean_expr_has_loose_bvar : expr -> Lean_nat.nat -> lean_bool

(** Whether the loose bound variable of the given index occurs in a term. *)
val has_loose_bvar : expr -> int -> bool

(** [lean_expr_lift_loose_bvars e s d] is [e] with its loose bound variables of
    index [s] or more lifted by [d]: [Expr.liftLooseBVars]. A lifted index of
    2^20 - 1 or more causes an internal panic. As in Lean, [e] is returned
    unchanged if [d] is 2^63 or more. *)
val lean_expr_lift_loose_bvars : expr -> Lean_nat.nat -> Lean_nat.nat -> expr

(** [lean_expr_lower_loose_bvars e s d] is [e] with its loose bound variables of
    index [s] or more lowered by [d], or [e] itself if [s < d]:
    [Expr.lowerLooseBVars]. *)
val lean_expr_lower_loose_bvars : expr -> Lean_nat.nat -> Lean_nat.nat -> expr

(** [lower_loose_bvars e ~start ~by] is [e] with its loose bound variables of
    index [start] or more lowered by [by]. *)
val lower_loose_bvars : expr -> start:int -> by:int -> expr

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
    keeps eight entries for each hash (see [Cache]). *)
val lean_replace_expr : (expr -> expr option) -> expr -> expr

(** The step of a search, as returned by the function given to
    [lean_find_ext_expr]: Lean's [Expr.FindStep]. [Found] ends the search with
    the term. [Visit] continues the search in the subterms of the term, and
    [Done] continues it elsewhere. *)
type find_step =
  | Found
  | Visit
  | Done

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
val lean_expr_instantiate_level_params :
  expr -> Lean_name.name list -> Lean_level.level list -> expr
