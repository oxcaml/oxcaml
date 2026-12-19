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

open Lean_nat
open Lean_hash

(* The types below match Lean's, constructor for constructor and field for
   field. The compiler lays out Lean's constructors in the same way as OxCaml
   lays out these types. The [data] and [hash] fields are Lean's computed
   fields. *)

type name =
  | Anonymous
  | Str of
      { prefix : name;
        string : string;
        hash : int64_u
      }
  | Num of
      { prefix : name;
        number : nat;
        hash : int64_u
      }

type level =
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
[@@warning "-unused-constructor"]
(* Some levels are only created by compiled Lean code. *)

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

let[@inline] low32 (x : int64) = Int64.to_int x land 0xffff_ffff

let[@inline] nat_eq (a : nat) (b : nat) = tag (lean_nat_dec_eq a b) <> 0

let[@inline] nat_lt (a : nat) (b : nat) = tag (lean_nat_dec_lt a b) <> 0

let[@inline] nat_low64 (n : nat) = box_int64 (lean_uint64_of_nat n)

let string_hash s =
  box_int64 (murmur_hash s ~pos:0 ~len:(String.length s) #11L)

(* Names *)

let name_hash name =
  match name with
  | Anonymous -> 1723L
  | Str { hash; _ } -> box_int64 hash
  | Num { hash; _ } -> box_int64 hash

let anonymous = Anonymous

let mk_str prefix string =
  let hash = mix_hash (name_hash prefix) (string_hash string) in
  Str { prefix; string; hash = unbox_int64 hash }

let uint64_size = lean_nat_shiftl (nat_of_int 1) (nat_of_int 64)

let mk_num prefix number =
  let number_hash =
    if tag (lean_nat_dec_lt number uint64_size) <> 0
    then nat_low64 number
    else 17L
  in
  let hash = mix_hash (name_hash prefix) number_hash in
  Num { prefix; number; hash = unbox_int64 hash }

let rec name_eq a b =
  a == b
  ||
  match a, b with
  | Str a, Str b ->
    Int64.equal (box_int64 a.hash) (box_int64 b.hash)
    && String.equal a.string b.string
    && name_eq a.prefix b.prefix
  | Num a, Num b ->
    Int64.equal (box_int64 a.hash) (box_int64 b.hash)
    && nat_eq a.number b.number && name_eq a.prefix b.prefix
  | (Anonymous | Str _ | Num _), _ -> false

type component =
  | String of string
  | Number of nat

let rec components name acc =
  match name with
  | Anonymous -> acc
  | Str { prefix; string; _ } -> components prefix (String string :: acc)
  | Num { prefix; number; _ } -> components prefix (Number number :: acc)

(** Lean's [Name.cmp]: component by component from the root, a number being less
    than a string. *)
let name_compare a b =
  let rec go a b =
    match a, b with
    | [], [] -> 0
    | [], _ :: _ -> -1
    | _ :: _, [] -> 1
    | String _ :: _, Number _ :: _ -> 1
    | Number _ :: _, String _ :: _ -> -1
    | String x :: a, String y :: b ->
      let c = String.compare x y in
      if c <> 0 then c else go a b
    | Number x :: a, Number y :: b ->
      if nat_lt x y then -1 else if nat_lt y x then 1 else go a b
  in
  if a == b then 0 else go (components a []) (components b [])

let name_lt a b = name_compare a b < 0

let rec add_name buffer name =
  let add_prefix prefix =
    match prefix with
    | Anonymous -> ()
    | Str _ | Num _ ->
      add_name buffer prefix;
      Buffer.add_char buffer '.'
  in
  match name with
  | Anonymous -> Buffer.add_string buffer "[anonymous]"
  | Str { prefix; string; _ } ->
    add_prefix prefix;
    Buffer.add_string buffer
      (if String.equal string "" then "\xc2\xab\xc2\xbb" else string)
  | Num { prefix; number; _ } ->
    add_prefix prefix;
    Buffer.add_string buffer (nat_to_decimal number)

(* Levels *)

let level_data level =
  match level with
  | Zero -> 2221L
  | Succ { data; _ } -> box_int64 data
  | Max { data; _ } -> box_int64 data
  | Imax { data; _ } -> box_int64 data
  | Param { data; _ } -> box_int64 data
  | Level_mvar { data; _ } -> box_int64 data

let[@inline] level_hash level = low32 (level_data level)

let[@inline] level_depth level =
  Int64.to_int (Int64.shift_right_logical (level_data level) 40)

let level_kind level =
  match level with
  | Zero -> 0
  | Succ _ -> 1
  | Max _ -> 2
  | Imax _ -> 3
  | Param _ -> 4
  | Level_mvar _ -> 5

let lean_level_mk_data h (depth : nat) has_mvar has_param =
  if (not (is_small depth)) || small_nat_to_int depth > 0xff_ffff
  then Lean_exit.internal_panic "universe level depth is too big";
  unbox_int64
    (Int64.logor
       (Int64.of_int
          (low32 (box_int64 h)
          lor (tag has_mvar lsl 32)
          lor (tag has_param lsl 33)))
       (Int64.shift_left (Int64.of_int (small_nat_to_int depth)) 40))

let rec level_eq a b =
  a == b
  || level_hash a = level_hash b
     &&
     match a, b with
     | Param a, Param b -> name_eq a.name b.name
     | Level_mvar a, Level_mvar b -> name_eq a.name b.name
     | Succ x, Succ y ->
       level_depth a = level_depth b && level_eq x.level y.level
     | Max { lhs; rhs; _ }, Max { lhs = lhs'; rhs = rhs'; _ }
     | Imax { lhs; rhs; _ }, Imax { lhs = lhs'; rhs = rhs'; _ } ->
       level_depth a = level_depth b && level_eq lhs lhs' && level_eq rhs rhs'
     | (Zero | Succ _ | Max _ | Imax _ | Param _ | Level_mvar _), _ -> false

let lean_level_eq a b = untag (Bool.to_int (level_eq a b))

let rec levels_eq (a : level list) (b : level list) =
  match a, b with
  | [], [] -> true
  | x :: a, y :: b -> level_eq x y && levels_eq a b
  | [], _ :: _ | _ :: _, [] -> false

let rec level_lt a b ~use_hash =
  let branches x_lhs x_rhs y_lhs y_rhs =
    if level_eq x_lhs y_lhs
    then level_lt x_rhs y_rhs ~use_hash
    else level_lt x_lhs y_lhs ~use_hash
  in
  if a == b
  then false
  else if level_depth a <> level_depth b
  then level_depth a < level_depth b
  else if level_kind a <> level_kind b
  then level_kind a < level_kind b
  else if use_hash && level_hash a <> level_hash b
  then level_hash a < level_hash b
  else if level_eq a b
  then false
  else
    match a, b with
    | Param a, Param b -> name_lt a.name b.name
    | Level_mvar a, Level_mvar b -> name_lt a.name b.name
    | Max { lhs; rhs; _ }, Max { lhs = lhs'; rhs = rhs'; _ }
    | Imax { lhs; rhs; _ }, Imax { lhs = lhs'; rhs = rhs'; _ } ->
      branches lhs rhs lhs' rhs'
    | Succ x, Succ y -> level_lt x.level y.level ~use_hash
    | (Zero | Succ _ | Max _ | Imax _ | Param _ | Level_mvar _), _ -> false

let rec levels_lt (a : level list) (b : level list) ~use_hash =
  match a, b with
  | [], _ :: _ -> true
  | _, [] -> false
  | x :: a, y :: b ->
    if level_eq x y then levels_lt a b ~use_hash else level_lt x y ~use_hash

let rec level_is_explicit level =
  match level with
  | Zero -> true
  | Succ { level; _ } -> level_is_explicit level
  | Max _ | Imax _ | Param _ | Level_mvar _ -> false

let[@inline] level_has_mvar level =
  Int64.to_int (level_data level) land (1 lsl 32) <> 0

let[@inline] level_has_param level =
  Int64.to_int (level_data level) land (1 lsl 33) <> 0

(* The constructors of levels that have sublevels. Their data is computed as by
   the computed field [Level.data] of Lean's [Level.lean]. *)

let mk_level_data ~hash ~depth ~has_mvar ~has_param =
  lean_level_mk_data (unbox_int64 hash) (nat_of_int depth)
    (untag (Bool.to_int has_mvar))
    (untag (Bool.to_int has_param))

let mk_succ level =
  let hash = mix_hash 2243L (Int64.of_int (level_hash level)) in
  let data =
    mk_level_data ~hash
      ~depth:(level_depth level + 1)
      ~has_mvar:(level_has_mvar level) ~has_param:(level_has_param level)
  in
  Succ { level; data }

let binary_level_data ~seed lhs rhs =
  let operands =
    mix_hash (Int64.of_int (level_hash lhs)) (Int64.of_int (level_hash rhs))
  in
  mk_level_data ~hash:(mix_hash seed operands)
    ~depth:(max (level_depth lhs) (level_depth rhs) + 1)
    ~has_mvar:(level_has_mvar lhs || level_has_mvar rhs)
    ~has_param:(level_has_param lhs || level_has_param rhs)

let mk_max lhs rhs =
  Max { lhs; rhs; data = binary_level_data ~seed:2251L lhs rhs }

let mk_imax lhs rhs =
  Imax { lhs; rhs; data = binary_level_data ~seed:2267L lhs rhs }

(** The number of leading successors of a level: Lean's [Level.getOffset]. *)
let level_offset level =
  let rec go level offset =
    match level with
    | Succ { level; _ } -> go level (offset + 1)
    | Zero | Max _ | Imax _ | Param _ | Level_mvar _ -> offset
  in
  go level 0

(** A level without its leading successors: Lean's [Level.getLevelOffset]. *)
let rec level_base level =
  match level with
  | Succ { level; _ } -> level_base level
  | Zero | Max _ | Imax _ | Param _ | Level_mvar _ -> level

let level_is_zero level =
  match level with
  | Zero -> true
  | Succ _ | Max _ | Imax _ | Param _ | Level_mvar _ -> false

(** Lean's [Level.isNeverZero]. *)
let rec level_is_never_zero level =
  match level with
  | Zero | Param _ | Level_mvar _ -> false
  | Succ _ -> true
  | Max { lhs; rhs; _ } -> level_is_never_zero lhs || level_is_never_zero rhs
  | Imax { rhs; _ } -> level_is_never_zero rhs

(** Lean's [mkLevelMaxCore]: a level equivalent to [max u v] that is one of [u]
    and [v], if a cheap test finds one, and [otherwise ()] if not. *)
let simplify_max u v ~otherwise =
  let subsumes u v =
    (level_is_explicit v && level_offset u >= level_offset v)
    ||
    match u with
    | Max { lhs; rhs; _ } -> level_eq v lhs || level_eq v rhs
    | Zero | Succ _ | Imax _ | Param _ | Level_mvar _ -> false
  in
  if level_eq u v
  then u
  else if level_is_zero u
  then v
  else if level_is_zero v
  then u
  else if subsumes u v
  then u
  else if subsumes v u
  then v
  else if level_eq (level_base u) (level_base v)
  then if level_offset u >= level_offset v then u else v
  else otherwise ()

(** Lean's [mkLevelIMaxCore]: a simpler level equivalent to [imax u v], if a
    cheap test finds one, and [otherwise ()] if not. *)
let simplify_imax u v ~otherwise =
  if level_is_never_zero v
  then simplify_max u v ~otherwise:(fun () -> mk_max u v)
  else if level_is_zero v
  then v
  else if level_is_zero u
  then v
  else if level_eq u v
  then u
  else otherwise ()

(** Lean's [Level.instantiateParams]: [level] with each parameter whose name is
    in [params] replaced by the level at the same position in [levels]. As in
    Lean, each [max] and [imax] that has a parameter is simplified, even if no
    parameter in it was replaced. *)
let level_instantiate_params level (params : name list) (levels : level list) =
  let rec assigned name params levels =
    match params, levels with
    | param :: params, level :: levels ->
      if name_eq param name then Some level else assigned name params levels
    | [], _ | _ :: _, [] -> None
  in
  let rec go level =
    if not (level_has_param level)
    then level
    else
      match level with
      | Zero | Level_mvar _ -> level
      | Param { name; _ } ->
        Option.value (assigned name params levels) ~default:level
      | Succ { level = old; _ } ->
        let new_ = go old in
        if new_ == old then level else mk_succ new_
      | Max { lhs; rhs; _ } ->
        let new_lhs = go lhs in
        let new_rhs = go rhs in
        simplify_max new_lhs new_rhs ~otherwise:(fun () ->
            if new_lhs == lhs && new_rhs == rhs
            then level
            else mk_max new_lhs new_rhs)
      | Imax { lhs; rhs; _ } ->
        let new_lhs = go lhs in
        let new_rhs = go rhs in
        simplify_imax new_lhs new_rhs ~otherwise:(fun () ->
            if new_lhs == lhs && new_rhs == rhs
            then level
            else mk_imax new_lhs new_rhs)
  in
  go level

let rec add_level buffer level =
  let add_child level =
    match level with
    | Param _ | Level_mvar _ -> add_level buffer level
    | Zero | Succ _ | Max _ | Imax _ ->
      if level_is_explicit level
      then add_level buffer level
      else (
        Buffer.add_char buffer '(';
        add_level buffer level;
        Buffer.add_char buffer ')')
  in
  (* [max] and [imax] associate to the right. *)
  let rec add_operands ~is_max lhs rhs =
    add_child lhs;
    Buffer.add_char buffer ' ';
    match rhs with
    | Max { lhs; rhs; _ } when is_max -> add_operands ~is_max lhs rhs
    | Imax { lhs; rhs; _ } when not is_max -> add_operands ~is_max lhs rhs
    | Zero | Succ _ | Max _ | Imax _ | Param _ | Level_mvar _ -> add_child rhs
  in
  if level_is_explicit level
  then Buffer.add_string buffer (Int.to_string (level_depth level))
  else
    match level with
    | Zero -> ()
    | Param { name; _ } -> add_name buffer name
    | Level_mvar { name; _ } ->
      Buffer.add_char buffer '?';
      add_name buffer name
    | Succ { level; _ } ->
      Buffer.add_string buffer "succ ";
      add_child level
    | Max { lhs; rhs; _ } ->
      Buffer.add_string buffer "max ";
      add_operands ~is_max:true lhs rhs
    | Imax { lhs; rhs; _ } ->
      Buffer.add_string buffer "imax ";
      add_operands ~is_max:false lhs rhs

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

(* Information recorded about terms during a traversal. A term is identified by
   its physical identity and a number. Shallow terms are not recorded, since
   they are cheap to traverse again.

   Terms are found by their hash, so equal terms that are separate objects have
   the same key. Only the [per_key] most recent entries of a key are kept, so
   that a lookup takes constant time when a term has many such subterms. Lean
   does not record a subterm that is not shared. A term whose entry was dropped
   is traversed again if it is encountered again. A traversal can therefore take
   much longer than in Lean on a term that has, at several levels of nesting,
   more than [per_key] equal subterms that are separate objects and that each
   occur several times.

   A cache created with [~unrecorded:n] ignores the first [n] additions. A
   search uses this, since it records terms only to avoid visiting them again,
   and recording a term costs much more than visiting a small term again. *)
module Cache : sig
  type 'a t

  val create : ?unrecorded:int -> unit -> 'a t

  val is_cached : expr -> bool

  val find : 'a t -> expr -> int -> 'a option

  val add : 'a t -> expr -> int -> 'a -> unit
end = struct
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

(* The number of terms that a search visits before it starts to record them. *)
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

(* Equality *)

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

(** The bounds of the part of its string that a raw substring denotes, as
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

(** A total order on syntax whose equivalence is Lean's [Syntax.structEq], which
    ignores source positions. The order is as follows:
    {ul
     {- [missing];}
     {- nodes, by kind, number of arguments and arguments;}
     {- atoms, by their text;}
     {- identifiers, by their raw text, name and resolutions.}} *)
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
   comparing it. Lean charges for every field of every object reachable from
   the syntax, every element of an array, and every byte of a string and of a
   big number. Shared objects are counted each time they are reached. *)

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

(** Whether two expressions are equal, up to the names and kinds of binders
    unless [binders] is set. A pair of subterms that has already been seen is
    not compared again. *)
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
    if Nativeint.compare budget 0n < 0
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

(* Orderings *)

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

(* Printing, for debugging *)

let rec name_root name =
  match name with
  | Anonymous -> name
  | Str { prefix = Anonymous; _ } | Num { prefix = Anonymous; _ } -> name
  | Str { prefix; _ } | Num { prefix; _ } -> name_root prefix

let is_numerical_name name =
  match name_root name with Num _ -> true | Anonymous | Str _ -> false

(** Whether [e] contains a constant whose name starts with [name], or the free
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

(** Lean's [Name.modifyBase]. Applies [f] to the part of a name that precedes
    its macro scopes, then puts the macro scopes back. The macro scopes start at
    the last [_@] component. As in Lean, a name that has no [_@] component but
    whose last string component is [_hyg] is treated as the anonymous name. Lean
    also panics for such a name, so [panic] is called with the message of that
    panic. A name ending with [_hyg] has no scopes to put back. *)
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

(** Lean's [Name.appendIndexAfter]. *)
let append_index name i ~panic =
  let suffix = "_" ^ Int.to_string i in
  modify_base name ~panic (fun name ->
      match name with
      | Str { prefix; string; _ } -> mk_str prefix (string ^ suffix)
      | Anonymous | Num _ -> mk_str name suffix)

(** The body of a binder named [name], with the bound variable replaced by a
    free variable that does not occur in [body], together with the name of that
    free variable. *)
let open_binder name body ~panic =
  let name = if is_numerical_name name then mk_str Anonymous "x" else name in
  let rec pick candidate i =
    if uses_name body candidate
    then pick (append_index name i ~panic) (i + 1)
    else candidate
  in
  let name = pick name 1 in
  lean_expr_instantiate1 body (mk_fvar name), name

(** A metavariable's name, with its first component replaced by [M] if that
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

(** Lean's [escaped], which prints a string as a C string, that is, up to its
    first NUL character. *)
let add_escaped buffer s =
  let s =
    match String.index_opt s '\000' with Some i -> String.sub s 0 i | None -> s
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
