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

(* This module follows Lean's [src/kernel/level.cpp], except that
   [level_instantiate_params] follows [Level.instantiateParams] of
   [src/Lean/Level.lean]. The cached data of a level is the computed field
   [Level.data] of [src/Lean/Level.lean], from which the seeds 2221, 2243, 2251
   and 2267 come. *)

open Lean_nat
open Lean_hash
open Lean_name

(* The type below matches Lean's, constructor for constructor and field for
   field. The compiler lays out Lean's constructors in the same way as OxCaml
   lays out this type. The [data] field is Lean's computed field. *)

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
