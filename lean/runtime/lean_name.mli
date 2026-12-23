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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Lean's [Name], and helpers shared by the modules that implement Lean's
    kernel terms. *)

(** Lean's [Name]. [hash] is the hash that Lean caches. *)
type name =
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

(** The low 32 bits of a hash. *)
val low32 : int64 -> int

(** Whether two natural numbers are equal. *)
val nat_eq : Lean_nat.nat -> Lean_nat.nat -> bool

(** Whether a natural number is less than another. *)
val nat_lt : Lean_nat.nat -> Lean_nat.nat -> bool

(** A natural number modulo 2^64: [UInt64.ofNat]. *)
val nat_low64 : Lean_nat.nat -> int64

(** The hash of a name: [Name.hash]. *)
val name_hash : name -> int64

(** The empty name: [Name.anonymous]. *)
val anonymous : name

(** A name with a string component appended, and its hash: [Name.str]. *)
val mk_str : name -> String.t -> name

(** A name with a numeric component appended, and its hash: [Name.num]. *)
val mk_num : name -> Lean_nat.nat -> name

(** Whether two names are equal. The hashes of two names that have the same
    constructor are compared before their components. *)
val name_eq : name -> name -> bool

(** Lean's [Name.cmp]: component by component from the root, a number being less
    than a string. *)
val name_compare : name -> name -> int

(** Whether a name is less than another by [name_compare]. *)
val name_lt : name -> name -> bool

(** Appends a name to a buffer, as Lean's kernel prints it. *)
val add_name : Buffer.t -> name -> unit
