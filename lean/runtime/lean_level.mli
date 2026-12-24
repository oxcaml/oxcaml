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

(*= OxCaml-Written-By: ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Lean's [Level]. *)

(** A Lean [Bool]: see [Lean_prim.lean_bool]. *)
type lean_bool := Lean_prim.lean_bool

(** Lean's [Level]. The low 32 bits of [data] contain the hash. Bit 32 records
    whether the level has metavariables and bit 33 whether it has parameters.
    The depth is stored from bit 40 upwards. *)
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
      { name : Lean_name.name;
        data : int64_u
      }
  | Level_mvar of
      { name : Lean_name.name;
        data : int64_u
      }

(** The cached data of a level, computed from its hash, its depth and whether it
    has metavariables and parameters: [Level.mkData]. A depth of 2^24 or more
    causes an internal panic. *)
val lean_level_mk_data :
  int64_u -> Lean_nat.nat -> lean_bool -> lean_bool -> int64_u

(** Whether two levels are equal, comparing their hashes first: [Level.beq]. *)
val lean_level_eq : level -> level -> lean_bool

(** The hash of a level, from its cached data. *)
val level_hash : level -> int

(** Whether two levels are equal, comparing their hashes first. *)
val level_eq : level -> level -> bool

(** Whether two lists of levels are equal, element by element. *)
val levels_eq : level list -> level list -> bool

(** The order of the kernel on levels: [is_lt] of [level.cpp]. With
    [~use_hash:true], the hashes are compared before the structure. *)
val level_lt : level -> level -> use_hash:bool -> bool

(** The lexicographic extension of [level_lt] to lists. *)
val levels_lt : level list -> level list -> use_hash:bool -> bool

(** Whether a level has metavariables, from its cached data. *)
val level_has_mvar : level -> bool

(** Whether a level has parameters, from its cached data. *)
val level_has_param : level -> bool

(** Lean's [Level.instantiateParams]: [level] with each parameter whose name is
    in [params] replaced by the level at the same position in [levels]. As in
    Lean, each [max] and [imax] that has a parameter is simplified, even if no
    parameter in it was replaced. *)
val level_instantiate_params :
  level -> Lean_name.name list -> level list -> level

(** Appends a level to a buffer, as Lean's kernel prints it. *)
val add_level : Buffer.t -> level -> unit
