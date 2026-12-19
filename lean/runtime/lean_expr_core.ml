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

(* This module follows Lean's [src/kernel/expr.cpp] for the cached data, the
   constructors and the operations on loose bound variables. It follows
   [replace_fn.cpp] for [replace] and the instantiation of level parameters,
   [for_each_fn.cpp] for searches, and [instantiate.cpp] and [abstract.cpp],
   all in [src/kernel]. The cached data of a term is the computed field
   [Expr.data] of [src/Lean/Expr.lean], from which the seeds 5, 7, 11, 13, 19,
   23, 29, 31, 37 and 41 come. [lean_expr_mk_data] and [lean_expr_mk_app_data]
   implement [Expr.mkData] and [Expr.mkAppData] of the same file, as in
   [src/kernel/expr.cpp].

   During a traversal, Lean decides which terms to cache from their reference
   counts. There are no reference counts here, so a term is cached by its
   stored hash and physical equality, once it is deep enough for sharing to
   matter. *)

open Lean_nat
open Lean_hash
open Lean_name
open Lean_level

(* The types below match Lean's, constructor for constructor and field for
   field. The compiler lays out Lean's constructors in the same way as OxCaml
   lays out these types. The [data] fields are Lean's computed fields. *)

type literal =
  | Nat_val of nat
  | Str_val of string
  | Byte_array_val of Lean_sarray.Byte_array.t

type substring =
  { str : string;
    start : nat;
    stop : nat
  }

type preresolved =
  | Namespace of name
  | Decl of name * string list

(* Lean's [SourceInfo]. *)
type source_info =
  | No_info
  | Original of
      { leading : substring;
        pos : nat;
        trailing : substring;
        end_pos : nat
      }
  | Synthetic of
      { pos : nat;
        end_pos : nat;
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
  | Of_nat of nat
  | Of_int of lean_int
  | Of_syntax of syntax

type kvmap = (name * data_value) list

type expr =
  | Bvar of
      { idx : nat;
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
        idx : nat;
        expr : expr;
        data : int64_u
      }
[@@warning "-unused-constructor"]
(* As for levels, some terms are only created by compiled Lean code. *)

(* The cached data of expressions. This contains the hash in the low 32 bits,
   then eight bits of approximate depth, four flags and the loose bound
   variable range. *)

let has_fvar_flag = 1

let has_expr_mvar_flag = 2

let has_level_mvar_flag = 4

let has_level_param_flag = 8

let expr_data e =
  match e with
  | Bvar { data; _ } -> box_int64 data
  | Fvar { data; _ } -> box_int64 data
  | Mvar { data; _ } -> box_int64 data
  | Sort { data; _ } -> box_int64 data
  | Const { data; _ } -> box_int64 data
  | App { data; _ } -> box_int64 data
  | Lam { data; _ } -> box_int64 data
  | Forall { data; _ } -> box_int64 data
  | Let { data; _ } -> box_int64 data
  | Lit { data; _ } -> box_int64 data
  | Mdata { data; _ } -> box_int64 data
  | Proj { data; _ } -> box_int64 data

let lean_expr_data e = unbox_int64 (expr_data e)

let[@inline] data_depth data = (Int64.to_int data lsr 32) land 255

let[@inline] data_flags data = (Int64.to_int data lsr 40) land 15

let[@inline] data_range data = Int64.to_int (Int64.shift_right_logical data 44)

let[@inline] expr_hash e = low32 (expr_data e)

let[@inline] loose_bvar_range e = data_range (expr_data e)

let[@inline] has_flags e flags = data_flags (expr_data e) land flags <> 0

let expr_kind e =
  match e with
  | Bvar _ -> 0
  | Fvar _ -> 1
  | Mvar _ -> 2
  | Sort _ -> 3
  | Const _ -> 4
  | App _ -> 5
  | Lam _ -> 6
  | Forall _ -> 7
  | Let _ -> 8
  | Lit _ -> 9
  | Mdata _ -> 10
  | Proj _ -> 11

(* The largest loose bound variable range that the cached data can hold. *)
let max_range = 0xf_ffff

let mk_data ~hash ~range ~depth ~flags =
  if range > max_range
  then Lean_exit.internal_panic "too many bound variables"
  else
    Int64.logor
      (Int64.of_int (hash lor (min depth 255 lsl 32) lor (flags lsl 40)))
      (Int64.shift_left (Int64.of_int range) 44)

let lean_expr_mk_data hash (range : nat) depth has_fvar has_expr_mvar
    has_level_mvar has_level_param =
  if not (is_small range)
  then Lean_exit.internal_panic "too many bound variables";
  let flags =
    tag has_fvar
    lor (tag has_expr_mvar lsl 1)
    lor (tag has_level_mvar lsl 2)
    lor (tag has_level_param lsl 3)
  in
  unbox_int64
    (mk_data ~hash:(tag hash) ~range:(small_nat_to_int range) ~depth:(tag depth)
       ~flags)

let app_data f a =
  let hash = mix_hash32 (low32 f) (low32 a) in
  mk_data ~hash
    ~range:(max (data_range f) (data_range a))
    ~depth:(max (data_depth f) (data_depth a) + 1)
    ~flags:(data_flags f lor data_flags a)

let lean_expr_mk_app_data f a =
  unbox_int64 (app_data (box_int64 f) (box_int64 a))

(* Constructors *)

let mk_bvar (idx : nat) =
  (* The index is compared before one is added to it, since the addition
     overflows for the largest small number. *)
  if not (is_small idx && small_nat_to_int idx < max_range)
  then Lean_exit.internal_panic "too many bound variables"
  else
    let hash = low32 (mix_hash 7L (nat_low64 idx)) in
    let range = small_nat_to_int idx + 1 in
    Bvar { idx; data = unbox_int64 (mk_data ~hash ~range ~depth:0 ~flags:0) }

let mk_fvar name =
  let hash = low32 (mix_hash 13L (name_hash name)) in
  let data = mk_data ~hash ~range:0 ~depth:0 ~flags:has_fvar_flag in
  Fvar { name; data = unbox_int64 data }

let mk_app fn arg =
  App { fn; arg; data = unbox_int64 (app_data (expr_data fn) (expr_data arg)) }

let level_flags level =
  (if level_has_mvar level then has_level_mvar_flag else 0)
  lor if level_has_param level then has_level_param_flag else 0

let mk_sort level =
  let hash = low32 (mix_hash 11L (Int64.of_int (level_hash level))) in
  let data = mk_data ~hash ~range:0 ~depth:0 ~flags:(level_flags level) in
  Sort { level; data = unbox_int64 data }

let mk_const name (levels : level list) =
  (* Lean's hash of a list: the hashes of its elements mixed into 7. *)
  let levels_hash =
    List.fold_left
      (fun hash level -> mix_hash hash (Int64.of_int (level_hash level)))
      7L levels
  in
  let hash = low32 (mix_hash 5L (mix_hash (name_hash name) levels_hash)) in
  let flags =
    List.fold_left (fun flags level -> flags lor level_flags level) 0 levels
  in
  let data = mk_data ~hash ~range:0 ~depth:0 ~flags in
  Const { name; levels; data = unbox_int64 data }

let binder_data seed ty body =
  let ty = expr_data ty and body = expr_data body in
  mk_data
    ~hash:(mix_hash32 (mix_hash32 seed (low32 ty)) (low32 body))
    ~range:(max (data_range ty) (data_range body - 1))
    ~depth:(max (data_depth ty) (data_depth body) + 1)
    ~flags:(data_flags ty lor data_flags body)

let let_data ~nondep ty value body =
  let ty = expr_data ty and value = expr_data value and body = expr_data body in
  let seed = if tag nondep <> 0 then 41 else 37 in
  mk_data
    ~hash:
      (mix_hash32
         (mix_hash32 (mix_hash32 seed (low32 ty)) (low32 value))
         (low32 body))
    ~range:(max (max (data_range ty) (data_range value)) (data_range body - 1))
    ~depth:(max (max (data_depth ty) (data_depth value)) (data_depth body) + 1)
    ~flags:(data_flags ty lor data_flags value lor data_flags body)

(** The data of a term whose only subterm is [e]. The range and flags are those
    of [e], the depth is one more than that of [e], and the hash is [hash]. *)
let wrapper_data ~hash e =
  let e = expr_data e in
  mk_data ~hash ~range:(data_range e)
    ~depth:(data_depth e + 1)
    ~flags:(data_flags e)

let mdata_data e = wrapper_data ~hash:(mix_hash32 19 (expr_hash e)) e

let mk_mdata mdata expr =
  Mdata { mdata; expr; data = unbox_int64 (mdata_data expr) }

let proj_data struct_name (idx : nat) e =
  let seed = mix_hash 23L (mix_hash (name_hash struct_name) (nat_low64 idx)) in
  wrapper_data ~hash:(mix_hash32 (low32 seed) (expr_hash e)) e

(* [e] with new subterms, or [e] itself if the new subterms are physically
   equal to the old ones. *)

let update_app e fn arg =
  match e with
  | App a when a.fn == fn && a.arg == arg -> e
  | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Forall _
  | Let _ | Lit _ | Mdata _ | Proj _ ->
    mk_app fn arg

let update_lam e ~name ~info ty body =
  match e with
  | Lam l when l.ty == ty && l.body == body -> e
  | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Forall _
  | Let _ | Lit _ | Mdata _ | Proj _ ->
    Lam { name; ty; body; data = unbox_int64 (binder_data 29 ty body); info }

let update_forall e ~name ~info ty body =
  match e with
  | Forall l when l.ty == ty && l.body == body -> e
  | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Forall _
  | Let _ | Lit _ | Mdata _ | Proj _ ->
    Forall { name; ty; body; data = unbox_int64 (binder_data 31 ty body); info }

let update_let e ~name ~nondep ty value body =
  match e with
  | Let l when l.ty == ty && l.value == value && l.body == body -> e
  | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Forall _
  | Let _ | Lit _ | Mdata _ | Proj _ ->
    let data = unbox_int64 (let_data ~nondep ty value body) in
    Let { name; ty; value; body; data; nondep }

let update_mdata e mdata expr =
  match e with
  | Mdata m when m.expr == expr -> e
  | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Forall _
  | Let _ | Lit _ | Mdata _ | Proj _ ->
    mk_mdata mdata expr

let update_proj e struct_name idx expr =
  match e with
  | Proj p when p.expr == expr -> e
  | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Forall _
  | Let _ | Lit _ | Mdata _ | Proj _ ->
    let data = unbox_int64 (proj_data struct_name idx expr) in
    Proj { struct_name; idx; expr; data }

module Cache = struct
  type 'a t =
    { mutable unrecorded : int;
      table : (int, (expr * int * 'a) list) Hashtbl.t Lazy.t
    }

  let per_key = 8

  let create ?(unrecorded = 0) () =
    { unrecorded; table = lazy (Hashtbl.create 64) }

  let[@inline] is_cached e = data_depth (expr_data e) > 2

  let[@inline] key e n = expr_hash e lxor (n * 0x9e37_79b1)

  let find t e n =
    if t.unrecorded > 0 || not (Lazy.is_val t.table)
    then None
    else
      match Hashtbl.find_opt (Lazy.force t.table) (key e n) with
      | None -> None
      | Some entries ->
        List.find_map
          (fun (e', n', value) ->
            if e == e' && n = n' then Some value else None)
          entries

  let rec first count l =
    match l with
    | [] -> []
    | x :: l -> if count = 0 then [] else x :: first (count - 1) l

  (* An entry for the same term and number is replaced. *)
  let add t e n value =
    if t.unrecorded > 0
    then t.unrecorded <- t.unrecorded - 1
    else
      let table = Lazy.force t.table in
      let key = key e n in
      match Hashtbl.find_opt table key with
      | None -> Hashtbl.add table key [e, n, value]
      | Some entries ->
        let others =
          List.filter (fun (e', n', _) -> not (e == e' && n = n')) entries
        in
        Hashtbl.replace table key ((e, n, value) :: first (per_key - 1) others)
end

let unrecorded_by_search = 1024

(** [e] with each subterm [m] under [offset] binders replaced by [f m offset],
    wherever that is not [None]. Subterms for which [skip] holds are left
    unchanged. With [~count_binders:false], [offset] is always 0, for an [f]
    that does not depend on it. A shared subterm is then visited once, however
    many binders its occurrences are under. *)
let replace ?(count_binders = true) e ~f ~skip =
  let cache = Cache.create () in
  let under_binder offset = if count_binders then offset + 1 else offset in
  let rec apply e offset =
    if skip e offset
    then e
    else if not (Cache.is_cached e)
    then visit e offset
    else
      match Cache.find cache e offset with
      | Some result -> result
      | None ->
        let result = visit e offset in
        Cache.add cache e offset result;
        result
  and visit e offset =
    match f e offset with
    | Some result -> result
    | None -> (
      match e with
      | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | Lit _ -> e
      | Mdata { mdata; expr; _ } -> update_mdata e mdata (apply expr offset)
      | Proj { struct_name; idx; expr; _ } ->
        update_proj e struct_name idx (apply expr offset)
      | App { fn; arg; _ } ->
        let fn = apply fn offset in
        update_app e fn (apply arg offset)
      | Lam { name; ty; body; info; _ } ->
        let ty = apply ty offset in
        update_lam e ~name ~info ty (apply body (under_binder offset))
      | Forall { name; ty; body; info; _ } ->
        let ty = apply ty offset in
        update_forall e ~name ~info ty (apply body (under_binder offset))
      | Let { name; ty; value; body; nondep; _ } ->
        let ty = apply ty offset in
        let value = apply value offset in
        update_let e ~name ~nondep ty value (apply body (under_binder offset)))
  in
  apply e 0

let lean_replace_expr (f : expr -> expr option) e =
  replace e ~count_binders:false ~skip:(fun _ _ -> false) ~f:(fun e _ -> f e)

let lean_expr_instantiate_level_params e (params : name list)
    (levels : level list) =
  let instantiate level = level_instantiate_params level params levels in
  replace e ~count_binders:false
    ~skip:(fun e _ -> not (has_flags e has_level_param_flag))
    ~f:(fun e _ ->
      match e with
      | Sort { level; _ } ->
        let new_level = instantiate level in
        Some (if new_level == level then e else mk_sort new_level)
      | Const { name; levels = old_levels; _ } ->
        let new_levels = List.map instantiate old_levels in
        Some
          (if List.for_all2 ( == ) new_levels old_levels
           then e
           else mk_const name new_levels)
      | Bvar _ | Fvar _ | Mvar _ | App _ | Lam _ | Forall _ | Let _ | Lit _
      | Mdata _ | Proj _ ->
        None)

(* Searching *)

type find_step =
  | Found
  | Visit
  | Done

(** The first subterm of [e] for which [step] returns [Found], in the order of
    Lean's [for_each_fn]: a term before its subterms, and those from left to
    right. The subterms of a term for which [step] returns [Done] are not
    searched. Unless [partial_apps] is set, [step] is not applied to the partial
    applications of an application, such as [f a] in [f a b]. The search records
    the subterms that it has visited (see [Cache]), so that a term with much
    sharing is not searched as a tree. *)
let find e ~partial_apps ~step =
  let visited = Cache.create ~unrecorded:unrecorded_by_search () in
  let found = ref None in
  let seen e =
    Cache.is_cached e
    &&
    match Cache.find visited e 0 with
    | Some () -> true
    | None ->
      Cache.add visited e 0 ();
      false
  in
  let rec go e =
    if Option.is_none !found && not (seen e)
    then
      match step e with
      | Found -> found := Some e
      | Done -> ()
      | Visit -> (
        match e with
        | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | Lit _ -> ()
        | Mdata { expr; _ } | Proj { expr; _ } -> go expr
        | App { fn; arg; _ } ->
          if partial_apps then go fn else go_head fn;
          go arg
        | Lam { ty; body; _ } | Forall { ty; body; _ } ->
          go ty;
          go body
        | Let { ty; value; body; _ } ->
          go ty;
          go value;
          go body)
  (* Searches the function of an application without applying [step] to the
     applications at its head. *)
  and go_head e =
    match e with
    | App { fn; arg; _ } ->
      go_head fn;
      go arg
    | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | Lam _ | Forall _ | Let _
    | Lit _ | Mdata _ | Proj _ ->
      go e
  in
  go e;
  !found

let lean_find_expr (p : expr -> bool) e =
  find e ~partial_apps:true ~step:(fun e -> if p e then Found else Visit)

let lean_find_ext_expr (step : expr -> find_step) e =
  find e ~partial_apps:false ~step

(* Loose bound variables *)

let has_loose_bvar e idx =
  let visited = Cache.create () in
  let rec go e offset =
    idx + offset < loose_bvar_range e
    &&
    if not (Cache.is_cached e)
    then visit e offset
    else
      match Cache.find visited e offset with
      | Some () -> false
      | None ->
        Cache.add visited e offset ();
        visit e offset
  and visit e offset =
    match e with
    | Bvar { idx = i; _ } -> is_small i && small_nat_to_int i = idx + offset
    | Fvar _ | Mvar _ | Sort _ | Const _ | Lit _ -> false
    | Mdata { expr; _ } | Proj { expr; _ } -> go expr offset
    | App { fn; arg; _ } -> go fn offset || go arg offset
    | Lam { ty; body; _ } | Forall { ty; body; _ } ->
      go ty offset || go body (offset + 1)
    | Let { ty; value; body; _ } ->
      go ty offset || go value offset || go body (offset + 1)
  in
  go e 0

let lean_expr_has_loose_bvar e (idx : nat) =
  untag (Bool.to_int (is_small idx && has_loose_bvar e (small_nat_to_int idx)))

let[@inline] below_range ~start e offset = start + offset >= loose_bvar_range e

let lift_loose_bvars e ~start ~by =
  if by = 0 || start >= loose_bvar_range e
  then e
  else
    replace e ~skip:(below_range ~start) ~f:(fun e offset ->
        match e with
        | Bvar { idx; _ } when not (nat_lt idx (nat_of_int (start + offset))) ->
          Some (mk_bvar (lean_nat_add idx (nat_of_int by)))
        | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Forall _
        | Let _ | Lit _ | Mdata _ | Proj _ ->
          None)

let lower_loose_bvars e ~start ~by =
  if by = 0 || start >= loose_bvar_range e
  then e
  else
    replace e ~skip:(below_range ~start) ~f:(fun e offset ->
        match e with
        | Bvar { idx; _ } when not (nat_lt idx (nat_of_int (start + offset))) ->
          Some (mk_bvar (lean_nat_sub idx (nat_of_int by)))
        | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Forall _
        | Let _ | Lit _ | Mdata _ | Proj _ ->
          None)

(* Lean's runtime holds the amount of a lift unboxed, so it only lifts by an
   amount below this bound. For an amount of this bound or more, Lean returns
   the expression unchanged. *)
let lean_scalar_bound = lean_nat_shiftl (nat_of_int 1) (nat_of_int 63)

let lean_expr_lift_loose_bvars e (start : nat) (by : nat) =
  if is_small start && is_small by
  then
    lift_loose_bvars e ~start:(small_nat_to_int start) ~by:(small_nat_to_int by)
  else if
    is_small start
    && small_nat_to_int start < loose_bvar_range e
    && nat_lt by lean_scalar_bound
  then
    (* A variable is lifted beyond the largest possible index. *)
    Lean_exit.internal_panic "too many bound variables"
  else e

let lean_expr_lower_loose_bvars e (start : nat) (by : nat) =
  if
    is_small start && is_small by
    && small_nat_to_int start >= small_nat_to_int by
  then
    lower_loose_bvars e ~start:(small_nat_to_int start)
      ~by:(small_nat_to_int by)
  else e

(** [e] with its loose bound variables [0] to [count - 1] replaced by [subst 0]
    to [subst (count - 1)], and the others lowered by [count]. As in Lean, [e]
    itself is returned for an empty substitution only with [~rev:false]. With
    [~rev:true], the loose bound variables of [e] are recreated. *)
let instantiate e ~rev ~count ~subst =
  if loose_bvar_range e = 0 || (count = 0 && not rev)
  then e
  else
    (* A substituted term is lifted once for each number of binders that it is
       placed under, and its occurrences under that number of binders share the
       result. If it were lifted at each occurrence, repeated substitution could
       double the size of a term at each step. Lean shares the result between
       the occurrences that are the same bound variable object. *)
    let lifted = lazy (Hashtbl.create 8) in
    let lift index offset =
      let value = subst index in
      if offset = 0 || loose_bvar_range value = 0
      then value
      else
        let lifted = Lazy.force lifted in
        match Hashtbl.find_opt lifted (index, offset) with
        | Some result -> result
        | None ->
          let result = lift_loose_bvars value ~start:0 ~by:offset in
          Hashtbl.add lifted (index, offset) result;
          result
    in
    replace e ~skip:(below_range ~start:0) ~f:(fun e offset ->
        match e with
        | Bvar { idx; _ } when not (nat_lt idx (nat_of_int offset)) ->
          if is_small idx && small_nat_to_int idx < offset + count
          then Some (lift (small_nat_to_int idx - offset) offset)
          else Some (mk_bvar (lean_nat_sub idx (nat_of_int count)))
        | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Forall _
        | Let _ | Lit _ | Mdata _ | Proj _ ->
          None)

let[@inline] array_get (a : Lean_array.t) i : expr =
  Obj.obj (Lean_value.to_obj (Lean_array.get a i))

let lean_expr_instantiate1 e (value : expr) =
  instantiate e ~rev:false ~count:1 ~subst:(fun _ -> value)

let lean_expr_instantiate e (subst : Lean_array.t) =
  instantiate e ~rev:false ~count:(Lean_array.size subst)
    ~subst:(array_get subst)

let lean_expr_instantiate_rev e (subst : Lean_array.t) =
  let count = Lean_array.size subst in
  instantiate e ~rev:true ~count ~subst:(fun i ->
      array_get subst (count - i - 1))

(** The range of [subst] from [start] to [stop], which must be valid. *)
let range ~what (start : nat) (stop : nat) (subst : Lean_array.t) =
  if
    is_small start && is_small stop
    && small_nat_to_int start <= small_nat_to_int stop
    && small_nat_to_int stop <= Lean_array.size subst
  then small_nat_to_int start, small_nat_to_int stop
  else Lean_exit.internal_panic ("invalid range for Expr." ^ what)

let lean_expr_instantiate_range e start stop (subst : Lean_array.t) =
  let start, stop = range ~what:"instantiateRange" start stop subst in
  instantiate e ~rev:false ~count:(stop - start) ~subst:(fun i ->
      array_get subst (start + i))

let lean_expr_instantiate_rev_range e start stop (subst : Lean_array.t) =
  let start, stop = range ~what:"instantiateRevRange" start stop subst in
  instantiate e ~rev:true ~count:(stop - start) ~subst:(fun i ->
      array_get subst (stop - i - 1))

(** [e] with the free variables and metavariables among the first [count]
    elements of [vars] replaced by bound variables. The last of these elements
    becomes the innermost bound variable. *)
let abstract e ~count (vars : Lean_array.t) =
  let flags = has_fvar_flag lor has_expr_mvar_flag lor has_level_mvar_flag in
  let rec find name ~is_fvar i =
    if i < 0
    then None
    else
      match array_get vars i with
      | Fvar { name = name'; _ } when is_fvar && name_eq name name' -> Some i
      | Mvar { name = name'; _ } when (not is_fvar) && name_eq name name' ->
        Some i
      | Bvar _ | Fvar _ | Mvar _ | Sort _ | Const _ | App _ | Lam _ | Forall _
      | Let _ | Lit _ | Mdata _ | Proj _ ->
        find name ~is_fvar (i - 1)
  in
  let bvar offset found =
    Option.map (fun i -> mk_bvar (nat_of_int (offset + count - i - 1))) found
  in
  if not (has_flags e flags)
  then e
  else
    replace e
      ~skip:(fun e _ -> not (has_flags e flags))
      ~f:(fun e offset ->
        match e with
        | Fvar { name; _ } -> bvar offset (find name ~is_fvar:true (count - 1))
        | Mvar { name; _ } -> bvar offset (find name ~is_fvar:false (count - 1))
        | Bvar _ | Sort _ | Const _ | App _ | Lam _ | Forall _ | Let _ | Lit _
        | Mdata _ | Proj _ ->
          None)

let lean_expr_abstract e (vars : Lean_array.t) =
  abstract e ~count:(Lean_array.size vars) vars

let lean_expr_abstract_range e (count : nat) (vars : Lean_array.t) =
  let size = Lean_array.size vars in
  let count =
    if is_small count then min (small_nat_to_int count) size else size
  in
  abstract e ~count vars
