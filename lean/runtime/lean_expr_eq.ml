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

(* This module follows Lean's [src/kernel/expr_eq_fn.cpp]. *)

open Lean_nat
open Lean_name
open Lean_level
open Lean_expr_core

let byte_arrays_compare (a : Lean_sarray.Byte_array.t) b =
  let c =
    Lean_sarray.Byte_array.compare_leaves a b (fun x y ~len ->
        let rec go i =
          if i = len
          then 0
          else
            let c =
              Char.compare (Bytes.unsafe_get x i) (Bytes.unsafe_get y i)
            in
            if c <> 0 then c else go (i + 1)
        in
        go 0)
  in
  if c <> 0 then c else Int.compare (Lean_sarray.size a) (Lean_sarray.size b)

(* The amount of work that a comparison may do before it stops (see
   [consume]). *)
type budget =
  { mutable remaining : int;
    mutable exhausted : bool;
    limited : bool
  }

let no_budget () = { remaining = max_int; exhausted = false; limited = false }

let consume budget amount =
  if amount > budget.remaining
  then (
    budget.exhausted <- true;
    false)
  else (
    budget.remaining <- budget.remaining - amount;
    true)

let strings_eq budget a b =
  a == b
  || String.length a = String.length b
     && consume budget (String.length a)
     && String.equal a b

(* The bounds of the part of its string that a raw substring denotes, as
   interpreted by Lean's [Substring.Raw.beq]. A bound that is not a valid
   position is treated as the end of the string, and an inverted substring is
   empty. *)
let substring_bounds (s : substring) =
  let size = String.length s.str in
  let repair (n : nat) =
    if not (is_small n)
    then size
    else
      let i = small_nat_to_int n in
      if i >= size
      then size
      else
        let c = Char.code (String.unsafe_get s.str i) in
        if
          c land 0x80 = 0
          || c land 0xe0 = 0xc0
          || c land 0xf0 = 0xe0
          || c land 0xf8 = 0xf0
        then i
        else size
  in
  let start = repair s.start in
  start, max start (repair s.stop)

let substrings_compare (a : substring) (b : substring) =
  let a_start, a_stop = substring_bounds a in
  let b_start, b_stop = substring_bounds b in
  let a_len = a_stop - a_start and b_len = b_stop - b_start in
  let rec go i =
    if i = min a_len b_len
    then Int.compare a_len b_len
    else
      let c =
        Char.compare
          (String.unsafe_get a.str (a_start + i))
          (String.unsafe_get b.str (b_start + i))
      in
      if c <> 0 then c else go (i + 1)
  in
  go 0

let preresolved_compare a b =
  match a, b with
  | Namespace a, Namespace b -> name_compare a b
  | Decl (a, fields), Decl (b, fields') ->
    let c = name_compare a b in
    if c <> 0 then c else List.compare String.compare fields fields'
  | Namespace _, Decl _ -> -1
  | Decl _, Namespace _ -> 1

let rec syntaxes_compare a b =
  match a, b with
  | Missing, Missing -> 0
  | Node (_, kind, args), Node (_, kind', args') ->
    let size = Lean_array.size args in
    let rec go i =
      if i = size
      then 0
      else
        let c =
          syntaxes_compare
            (Obj.obj (Lean_value.to_obj (Lean_array.get args i)))
            (Obj.obj (Lean_value.to_obj (Lean_array.get args' i)))
        in
        if c <> 0 then c else go (i + 1)
    in
    let c = name_compare kind kind' in
    if c <> 0
    then c
    else
      let c = Int.compare size (Lean_array.size args') in
      if c <> 0 then c else go 0
  | Atom (_, a), Atom (_, b) -> String.compare a b
  | Ident (_, raw, name, preresolved), Ident (_, raw', name', preresolved') ->
    let c = substrings_compare raw raw' in
    if c <> 0
    then c
    else
      let c = name_compare name name' in
      if c <> 0
      then c
      else List.compare preresolved_compare preresolved preresolved'
  | Missing, (Node _ | Atom _ | Ident _) -> -1
  | Node _, (Atom _ | Ident _) -> -1
  | Atom _, Ident _ -> -1
  | (Node _ | Atom _ | Ident _), Missing -> 1
  | (Atom _ | Ident _), Node _ -> 1
  | Ident _, Atom _ -> 1

(* The cost that Lean charges to a budgeted comparison of syntax before
   comparing it. Lean charges for every field of every object reachable from the
   syntax, every element of an array, and every byte of a string and of a big
   number. Shared objects are counted each time they are reached. *)

let charge_string budget s = consume budget (String.length s + 1)

(* In Lean, a big number is an array of 64-bit digits, and only a number with
   more than 63 bits is big. *)
let charge_nat budget (n : nat) =
  is_small n
  ||
  let bits = small_nat_to_int (lean_nat_log2 n) + 1 in
  bits <= 63 || consume budget (8 * ((bits + 63) / 64))

let rec charge_name budget name =
  match name with
  | Anonymous -> true
  | Str { prefix; string; _ } ->
    consume budget 2 && charge_name budget prefix && charge_string budget string
  | Num { prefix; number; _ } ->
    consume budget 2 && charge_name budget prefix && charge_nat budget number

let charge_substring budget (s : substring) =
  consume budget 3 && charge_string budget s.str && charge_nat budget s.start
  && charge_nat budget s.stop

let rec charge_list budget charge l =
  match l with
  | [] -> true
  | x :: l -> consume budget 2 && charge budget x && charge_list budget charge l

let charge_preresolved budget preresolved =
  match preresolved with
  | Namespace name -> consume budget 1 && charge_name budget name
  | Decl (name, fields) ->
    consume budget 2 && charge_name budget name
    && charge_list budget charge_string fields

(* The flag of [synthetic] is not an object. *)
let charge_source_info budget info =
  match info with
  | No_info -> true
  | Original { leading; pos; trailing; end_pos } ->
    consume budget 4
    && charge_substring budget leading
    && charge_nat budget pos
    && charge_substring budget trailing
    && charge_nat budget end_pos
  | Synthetic { pos; end_pos; canonical = _ } ->
    consume budget 2 && charge_nat budget pos && charge_nat budget end_pos

let rec charge_syntax budget syntax =
  match syntax with
  | Missing -> true
  | Node (info, kind, args) ->
    let size = Lean_array.size args in
    let rec go i =
      i = size
      || charge_syntax budget
           (Obj.obj (Lean_value.to_obj (Lean_array.get args i)))
         && go (i + 1)
    in
    consume budget 3
    && charge_source_info budget info
    && charge_name budget kind && consume budget size && go 0
  | Atom (info, string) ->
    consume budget 2
    && charge_source_info budget info
    && charge_string budget string
  | Ident (info, raw, name, preresolved) ->
    consume budget 4
    && charge_source_info budget info
    && charge_substring budget raw
    && charge_name budget name
    && charge_list budget charge_preresolved preresolved

(* The value itself is an object with one field. *)
let charge_syntax_value budget syntax =
  (not budget.limited) || (consume budget 1 && charge_syntax budget syntax)

let data_values_eq budget a b =
  a == b
  ||
  match a, b with
  | Of_string a, Of_string b -> strings_eq budget a b
  | Of_bool a, Of_bool b -> tag a = tag b
  | Of_name a, Of_name b -> name_eq a b
  | Of_nat a, Of_nat b -> nat_eq a b
  | Of_int a, Of_int b -> tag (lean_int_dec_eq a b) <> 0
  | Of_syntax a, Of_syntax b ->
    charge_syntax_value budget a
    && charge_syntax_value budget b
    && syntaxes_compare a b = 0
  | (Of_string _ | Of_bool _ | Of_name _ | Of_nat _ | Of_int _ | Of_syntax _), _
    ->
    false

let rec mdata_eq budget (a : kvmap) (b : kvmap) =
  a == b
  ||
  match a, b with
  | [], [] -> true
  | (key, value) :: a, (key', value') :: b ->
    consume budget 1 && name_eq key key'
    && data_values_eq budget value value'
    && mdata_eq budget a b
  | [], _ :: _ | _ :: _, [] -> false

let literals_eq budget a b =
  match a, b with
  | Nat_val a, Nat_val b -> nat_eq a b
  | Str_val a, Str_val b -> strings_eq budget a b
  | Byte_array_val a, Byte_array_val b ->
    a == b
    || Lean_sarray.size a = Lean_sarray.size b
       && consume budget (Lean_sarray.size a)
       && byte_arrays_compare a b = 0
  | (Nat_val _ | Str_val _ | Byte_array_val _), _ -> false

(* Whether two expressions are equal, up to the names and kinds of binders
   unless [binders] is set. A pair of subterms that has already been seen is not
   compared again. *)
let exprs_eq ?(budget = no_budget ()) ~binders a b =
  let seen = Cache.create () in
  let rec seen_before a b =
    Cache.is_cached a
    &&
    match Cache.find seen a 0 with
    | Some others when List.memq b others -> true
    | Some others ->
      (* At most eight terms are remembered for [a], so that the search above
         takes constant time. *)
      let others =
        if List.compare_length_with others 8 < 0 then others else []
      in
      Cache.add seen a 0 (b :: others);
      false
    | None ->
      Cache.add seen a 0 [b];
      false
  and eq ?(root = false) a b =
    a == b
    || expr_hash a = expr_hash b
       &&
       match a, b with
       | Bvar a, Bvar b -> nat_eq a.idx b.idx
       | Lit a, Lit b -> literals_eq budget a.literal b.literal
       | Mvar a, Mvar b -> name_eq a.name b.name
       | Fvar a, Fvar b -> name_eq a.name b.name
       | Sort a, Sort b -> level_eq a.level b.level
       | ( (Const _ | App _ | Lam _ | Forall _ | Let _ | Mdata _ | Proj _),
           (Const _ | App _ | Lam _ | Forall _ | Let _ | Mdata _ | Proj _) ) ->
         (* Terms of different kinds are found to differ before anything is
            charged. *)
         expr_kind a = expr_kind b
         && (((not root) && seen_before a b)
            || (consume budget 1 && structure_eq a b))
       | ( ( Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _
           | Forall _ | Let _ | Lit _ | Mdata _ | Proj _ ),
           _ ) ->
         false
  and structure_eq a b =
    match a, b with
    | Mdata a, Mdata b -> eq a.expr b.expr && mdata_eq budget a.mdata b.mdata
    | Proj a, Proj b ->
      eq a.expr b.expr
      && name_eq a.struct_name b.struct_name
      && nat_eq a.idx b.idx
    | Const a, Const b -> name_eq a.name b.name && levels_eq a.levels b.levels
    | App a, App b -> eq a.arg b.arg && spine_eq a.fn b.fn
    | Lam a, Lam b ->
      eq a.ty b.ty && eq a.body b.body
      && ((not binders) || (name_eq a.name b.name && tag a.info = tag b.info))
    | Forall a, Forall b ->
      eq a.ty b.ty && eq a.body b.body
      && ((not binders) || (name_eq a.name b.name && tag a.info = tag b.info))
    | Let a, Let b ->
      eq a.ty b.ty && eq a.value b.value && eq a.body b.body
      && tag a.nondep = tag b.nondep
      && ((not binders) || name_eq a.name b.name)
    | ( ( Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Forall _
        | Let _ | Lit _ | Mdata _ | Proj _ ),
        _ ) ->
      false
  and spine_eq a b =
    match a, b with
    | App a, App b -> consume budget 1 && eq a.arg b.arg && spine_eq a.fn b.fn
    | App _, _ -> false
    | ( ( Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | Lam _ | Forall _ | Let _
        | Lit _ | Mdata _ | Proj _ ),
        _ ) ->
      eq a b
  in
  eq ~root:true a b

let expr_eqv a b = exprs_eq ~binders:false a b

let lean_expr_eqv a b = untag (Bool.to_int (expr_eqv a b))

let lean_expr_equal a b = untag (Bool.to_int (exprs_eq ~binders:true a b))

(* [LBool]: false, true or undefined. *)
let budgeted ~binders a b budget =
  (* A [USize] above the largest [int] is treated as the largest [int]. *)
  let budget = box_nativeint budget in
  let remaining =
    if
      Nativeint.compare budget 0n < 0
      || Nativeint.compare budget (Nativeint.of_int max_int) > 0
    then max_int
    else Nativeint.to_int budget
  in
  let budget = { remaining; exhausted = false; limited = true } in
  if exprs_eq ~budget ~binders a b
  then untag 1
  else if budget.exhausted
  then untag 2
  else untag 0

let lean_expr_eqv_budgeted a b budget = budgeted ~binders:false a b budget

let lean_expr_equal_budgeted a b budget = budgeted ~binders:true a b budget
