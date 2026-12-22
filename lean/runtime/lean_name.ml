(*= OxCaml-Written-By: ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

(* This module follows Lean's [src/util/name.cpp] and [lean_name_eq] of
   [src/runtime/object.cpp]. The hash of a name is the computed field
   [Name.hash] of [src/Init/Prelude.lean], from which the seeds 1723 and 17
   come. The hash of a string is [lean_string_hash] of [src/runtime/object.cpp],
   whose seed is 11. *)

open Lean_nat
open Lean_hash

(* The type below matches Lean's, constructor for constructor and field for
   field. The compiler lays out Lean's constructors in the same way as OxCaml
   lays out this type. The [hash] field is Lean's computed field. *)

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

let low32 (x : int64) = Int64.to_int x land 0xffff_ffff

let nat_eq (a : nat) (b : nat) = tag (lean_nat_dec_eq a b) <> 0

let nat_lt (a : nat) (b : nat) = tag (lean_nat_dec_lt a b) <> 0

let nat_low64 (n : nat) = box_int64 (lean_uint64_of_nat n)

let string_hash s = box_int64 (hash_string s ~pos:0 ~len:(String.length s))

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
