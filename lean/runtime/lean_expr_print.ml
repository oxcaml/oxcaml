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

(* This module follows Lean's [src/library/print.cpp]. *)

open Lean_nat
open Lean_name
open Lean_level
open Lean_expr_core

let rec name_root name =
  match name with
  | Anonymous -> name
  | Str { prefix = Anonymous; _ } | Num { prefix = Anonymous; _ } -> name
  | Str { prefix; _ } | Num { prefix; _ } -> name_root prefix

let is_numerical_name name =
  match name_root name with Num _ -> true | Anonymous | Str _ -> false

(* Whether [e] contains a constant whose name starts with [name], or the free
   variable [name]. The search records the subterms that it has visited (see
   [Cache]), so that a term with much sharing is not searched as a tree. *)
let uses_name e name =
  let visited = Cache.create ~unrecorded:unrecorded_by_search () in
  let rec go e =
    if not (Cache.is_cached e)
    then visit e
    else
      match Cache.find visited e 0 with
      | Some () -> false
      | None ->
        Cache.add visited e 0 ();
        visit e
  and visit e =
    match e with
    | Const { name = name'; _ } -> name_eq (name_root name') name
    | Fvar { name = name'; _ } -> name_eq name' name
    | Bvar _ | Mvar _ | Sort _ | Lit _ -> false
    | Mdata { expr; _ } | Proj { expr; _ } -> go expr
    | App { fn; arg; _ } -> go fn || go arg
    | Lam { ty; body; _ } | Forall { ty; body; _ } -> go ty || go body
    | Let { ty; value; body; _ } -> go ty || go value || go body
  in
  go e

let rec has_macro_scopes name =
  match name with
  | Str { string; _ } -> String.equal string "_hyg"
  | Num { prefix; _ } -> has_macro_scopes prefix
  | Anonymous -> false

(* Lean's [Name.modifyBase]. Applies [f] to the part of a name that precedes its
   macro scopes, then puts the macro scopes back. The macro scopes start at the
   last [_@] component. As in Lean, a name that has no [_@] component but whose
   last string component is [_hyg] is treated as the anonymous name. Lean also
   panics for such a name, so [panic] is called with the message of that panic.
   A name ending with [_hyg] has no scopes to put back. *)
let modify_base name f ~panic =
  let rec split name =
    match name with
    | Anonymous -> None
    | Str { prefix; string = "_@" as string; _ } ->
      Some (prefix, fun base -> mk_str base string)
    | Str { prefix; string; _ } ->
      Option.map
        (fun (base, rebuild) -> base, fun base -> mk_str (rebuild base) string)
        (split prefix)
    | Num { prefix; number; _ } ->
      Option.map
        (fun (base, rebuild) -> base, fun base -> mk_num (rebuild base) number)
        (split prefix)
  in
  (* Lean's [extractMacroScopes] searches the components that precede [_hyg] for
     [_@], starting from the last. [extractMainModule] searches as far as the
     first numeric component, and [extractImported] searches the rest. The
     function that reaches the start of the name panics. *)
  let rec panicking_function name ~in_scopes =
    match name with
    | Anonymous -> "extractMainModule"
    | Str { prefix; _ } -> panicking_function prefix ~in_scopes:false
    | Num { prefix; _ } ->
      if in_scopes
      then panicking_function prefix ~in_scopes
      else "extractImported"
  in
  if not (has_macro_scopes name)
  then f name
  else
    match split name, name with
    | None, _ ->
      panic ("Error: unreachable @ " ^ panicking_function name ~in_scopes:true);
      f Anonymous
    | Some (base, _), (Anonymous | Str _) -> f base
    | Some (base, rebuild), Num _ -> rebuild (f base)

(* Lean's [Name.appendIndexAfter]. *)
let append_index name i ~panic =
  let suffix = "_" ^ Int.to_string i in
  modify_base name ~panic (fun name ->
      match name with
      | Str { prefix; string; _ } -> mk_str prefix (string ^ suffix)
      | Anonymous | Num _ -> mk_str name suffix)

(* The body of a binder named [name], with the bound variable replaced by a free
   variable that does not occur in [body], together with the name of that free
   variable. *)
let open_binder name body ~panic =
  let name = if is_numerical_name name then mk_str Anonymous "x" else name in
  let rec pick candidate i =
    if uses_name body candidate
    then pick (append_index name i ~panic) (i + 1)
    else candidate
  in
  let name = pick name 1 in
  lean_expr_instantiate1 body (mk_fvar name), name

(* A metavariable's name, with its first component replaced by [M] if that
   component is a number. *)
let rec fix_name name =
  match name with
  | Anonymous | Str { prefix = Anonymous; _ } -> name
  | Num { prefix = Anonymous; _ } -> mk_str Anonymous "M"
  | Str { prefix; string; _ } ->
    let fixed = fix_name prefix in
    if fixed == prefix then name else mk_str fixed string
  | Num { prefix; number; _ } ->
    let fixed = fix_name prefix in
    if fixed == prefix then name else mk_num fixed number

(* Lean's [escaped], which prints a string as a C string, that is, up to its
   first NUL character. *)
let add_escaped buffer s =
  let s =
    match String.index_opt s '\000' with
    | Some i -> String.sub s 0 i
    | None -> s
  in
  String.iter
    (fun c ->
      if Char.equal c '"' then Buffer.add_char buffer '\\';
      Buffer.add_char buffer c)
    s

let is_arrow e =
  match e with
  | Forall { body; _ } -> not (has_loose_bvar body 0)
  | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Let _ | Lit _
  | Mdata _ | Proj _ ->
    false

let is_default_arrow e =
  match e with
  | Forall { info; _ } -> tag info = 0 && is_arrow e
  | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Let _ | Lit _
  | Mdata _ | Proj _ ->
    false

let rec is_atomic e =
  match e with
  | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | Lit _ -> true
  | Proj { expr; _ } -> is_atomic expr
  | App _ | Lam _ | Forall _ | Let _ | Mdata _ -> false

let binder_brackets info =
  match tag info with
  | 1 -> "{", "}"
  | 2 -> "{{", "}}"
  | 3 -> "[", "]"
  | _ -> "(", ")"

let add_sort buffer level =
  let add s = Buffer.add_string buffer s in
  match level with
  | Zero -> add "Prop"
  | Succ { level = Zero; _ } -> add "Type"
  | Succ { level; _ } ->
    add "Type.{";
    add_level buffer level;
    add "}"
  | Max _ | Imax _ | Param _ | Level_mvar _ ->
    add "Sort.{";
    add_level buffer level;
    add "}"

let add_data_value buffer value =
  match value with
  | Of_bool b -> Buffer.add_string buffer (Int.to_string (tag b))
  | Of_name name -> add_name buffer name
  | Of_nat n -> Buffer.add_string buffer (nat_to_decimal n)
  | Of_string s -> add_escaped buffer s
  | Of_int _ | Of_syntax _ -> ()

let rec add_expr buffer e ~panic =
  let add s = Buffer.add_string buffer s in
  let add_child e =
    if is_atomic e
    then add_expr buffer e ~panic
    else (
      add "(";
      add_expr buffer e ~panic;
      add ")")
  in
  match e with
  | Mvar { name; _ } ->
    add "?";
    add_name buffer (fix_name name)
  | Fvar { name; _ } -> add_name buffer name
  | Mdata { mdata; expr; _ } ->
    add "[mdata ";
    List.iter
      (fun (key, value) ->
        add_name buffer key;
        add ":";
        add_data_value buffer value;
        add " ")
      mdata;
    add_expr buffer expr ~panic;
    add "]"
  | Proj { idx; expr; _ } ->
    add_child expr;
    add ".";
    add (nat_to_decimal (lean_nat_add idx (nat_of_int 1)))
  | Bvar { idx; _ } ->
    add "#";
    add (nat_to_decimal idx)
  | Const { name; levels; _ } -> (
    add_name buffer name;
    match levels with
    | [] -> ()
    | first :: rest ->
      add ".{";
      add_level buffer first;
      List.iter
        (fun level ->
          add ", ";
          add_level buffer level)
        rest;
      add "}")
  | App { fn; arg; _ } ->
    (match fn with
    | App _ -> add_expr buffer fn ~panic
    | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | Lam _ | Forall _ | Let _
    | Lit _ | Mdata _ | Proj _ ->
      add_child fn);
    add " ";
    add_child arg
  | Let { name; ty; value; body; nondep; _ } ->
    add (if tag nondep <> 0 then "have " else "let ");
    let body, name = open_binder name body ~panic in
    add_name buffer name;
    add " : ";
    add_expr buffer ty ~panic;
    add " := ";
    add_expr buffer value ~panic;
    add "; ";
    add_expr buffer body ~panic
  | Lam _ ->
    add "fun";
    add_binders buffer e ~panic
  | Forall { ty; body; _ } ->
    if is_default_arrow e
    then (
      add_child ty;
      add " -> ";
      let body = lower_loose_bvars body ~start:1 ~by:1 in
      if is_atomic body || is_default_arrow body
      then add_expr buffer body ~panic
      else add_child body)
    else (
      add "forall";
      add_binders buffer e ~panic)
  | Sort { level; _ } -> add_sort buffer level
  | Lit { literal = Nat_val n; _ } -> add (nat_to_decimal n)
  | Lit { literal = Str_val s; _ } ->
    add "\"";
    add_escaped buffer s;
    add "\""
  | Lit { literal = Byte_array_val b; _ } ->
    add "b\"<";
    add (Int.to_string (Lean_sarray.size b));
    add " bytes>\""

(* Prints the binders of nested functions, or of nested dependent function
   types, followed by the body. *)
and add_binders buffer e ~panic =
  let add s = Buffer.add_string buffer s in
  let add_binder name ty body info =
    let body, name = open_binder name body ~panic in
    let opening, closing = binder_brackets info in
    add " ";
    add opening;
    add_name buffer name;
    add " : ";
    add_expr buffer ty ~panic;
    add closing;
    body
  in
  let rec go e ~is_lambda =
    match e with
    | Lam { name; ty; body; info; _ } when is_lambda ->
      go (add_binder name ty body info) ~is_lambda
    | Forall { name; ty; body; info; _ }
      when (not is_lambda) && not (is_default_arrow e) ->
      go (add_binder name ty body info) ~is_lambda
    | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Forall _
    | Let _ | Lit _ | Mdata _ | Proj _ ->
      add (if is_lambda then " => " else ", ");
      add_expr buffer e ~panic
  in
  match e with
  | Lam _ -> go e ~is_lambda:true
  | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Forall _ | Let _
  | Lit _ | Mdata _ | Proj _ ->
    go e ~is_lambda:false

let dbg_to_string e ~panic =
  let buffer = Buffer.create 80 in
  add_expr buffer e ~panic;
  Buffer.contents buffer
