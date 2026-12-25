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

(*= OxCaml-Written-By: ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(* This module follows Lean's [src/library/expr_lt.cpp]. *)

open Lean_nat
open Lean_name
open Lean_level
open Lean_expr_core
open Lean_expr_eq

let literal_kind literal =
  match literal with Nat_val _ -> 0 | Str_val _ -> 1 | Byte_array_val _ -> 2

let literal_lt a b =
  match a, b with
  | Nat_val a, Nat_val b -> nat_lt a b
  | Str_val a, Str_val b -> String.compare a b < 0
  | Byte_array_val a, Byte_array_val b -> byte_arrays_compare a b < 0
  | (Nat_val _ | Str_val _ | Byte_array_val _), _ ->
    literal_kind a < literal_kind b

let data_value_kind value =
  match value with
  | Of_string _ -> 0
  | Of_bool _ -> 1
  | Of_name _ -> 2
  | Of_nat _ -> 3
  | Of_int _ -> 4
  | Of_syntax _ -> 5

(* Lean's C++ code leaves integers and syntax unordered, so its orders on
   expressions are not total. Here they are ordered. *)
let data_value_lt a b =
  match a, b with
  | Of_string a, Of_string b -> String.compare a b < 0
  | Of_bool a, Of_bool b -> tag a < tag b
  | Of_name a, Of_name b -> name_lt a b
  | Of_nat a, Of_nat b -> nat_lt a b
  | Of_int a, Of_int b -> tag (lean_int_dec_lt a b) <> 0
  | Of_syntax a, Of_syntax b -> syntaxes_compare a b < 0
  | (Of_string _ | Of_bool _ | Of_name _ | Of_nat _ | Of_int _ | Of_syntax _), _
    ->
    data_value_kind a < data_value_kind b

let entry_lt (key, value) (key', value') =
  if name_eq key key' then data_value_lt value value' else name_lt key key'

let rec mdata_lt (a : kvmap) (b : kvmap) =
  match a, b with
  | _, [] -> false
  | [], _ :: _ -> true
  | x :: a', y :: b' ->
    a != b && (entry_lt x y || ((not (entry_lt y x)) && mdata_lt a' b'))

let rec expr_lt a b ~use_hash =
  let lt a b = expr_lt a b ~use_hash in
  if a == b
  then false
  else if expr_kind a <> expr_kind b
  then expr_kind a < expr_kind b
  else if use_hash && expr_hash a <> expr_hash b
  then expr_hash a < expr_hash b
  else if expr_eqv a b
  then false
  else
    match a, b with
    | Lit a, Lit b -> literal_lt a.literal b.literal
    | Bvar a, Bvar b -> nat_lt a.idx b.idx
    | Mdata a, Mdata b ->
      if expr_eqv a.expr b.expr
      then mdata_lt a.mdata b.mdata
      else lt a.expr b.expr
    | Proj a, Proj b ->
      if not (expr_eqv a.expr b.expr)
      then lt a.expr b.expr
      else if not (name_eq a.struct_name b.struct_name)
      then name_lt a.struct_name b.struct_name
      else nat_lt a.idx b.idx
    | Const a, Const b ->
      if name_eq a.name b.name
      then levels_lt a.levels b.levels ~use_hash
      else name_lt a.name b.name
    | App a, App b ->
      if expr_eqv a.fn b.fn then lt a.arg b.arg else lt a.fn b.fn
    | Lam a, Lam b ->
      if expr_eqv a.ty b.ty then lt a.body b.body else lt a.ty b.ty
    | Forall a, Forall b ->
      if expr_eqv a.ty b.ty then lt a.body b.body else lt a.ty b.ty
    | Let a, Let b ->
      if tag a.nondep <> tag b.nondep
      then tag a.nondep < tag b.nondep
      else if not (expr_eqv a.ty b.ty)
      then lt a.ty b.ty
      else if not (expr_eqv a.value b.value)
      then lt a.value b.value
      else lt a.body b.body
    | Sort a, Sort b -> level_lt a.level b.level ~use_hash
    | Fvar a, Fvar b -> name_lt a.name b.name
    | Mvar a, Mvar b -> name_lt a.name b.name
    | ( ( Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Forall _
        | Let _ | Lit _ | Mdata _ | Proj _ ),
        _ ) ->
      false

let lean_expr_quick_lt a b = untag (Bool.to_int (expr_lt a b ~use_hash:true))

let lean_expr_lt a b = untag (Bool.to_int (expr_lt a b ~use_hash:false))
