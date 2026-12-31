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

(** Lean's [ShareCommon.shareCommon]. Returns the value in which any two equal
    constructors, arrays, strings or numbers are the same block. However, two
    equal constructors with a [Float32] field may remain distinct, because the
    unused half of the word containing the field can differ. Boxed numbers of
    different types also remain distinct. Lean makes one object of a boxed
    [Float], [UInt64] and [USize] with the same bits, because their
    representations there are the same. Closures, thunks, tasks, references and
    external objects are left unchanged and are not traversed. *)
val share_common : Lean_value.t -> Lean_value.t

(** Lean's [ShareCommon.StateFactory]: the functions that create, search and
    extend the map and the set of a [state]. They are Lean code. *)
type factory

(** Lean's [ShareCommon.State]: a map from the blocks already visited to their
    representatives, and the set of the representatives. Both are Lean values.
*)
type state

(** Lean's [ShareCommon.State.shareCommon]. As [share_common], except that two
    equal blocks also become the same block when they belong to values given to
    different calls, provided that each call receives the state returned by an
    earlier one. Returns the shared value and the new state. *)
val share_common_in_state :
  factory -> state -> Lean_value.t -> Lean_value.t * state

(** Whether two blocks have the same contents when their subterms are compared
    by physical equality: [ShareCommon.Internal.Object.eq]. The set of a [state]
    compares its elements with this function. *)
val equal : Lean_value.t -> Lean_value.t -> bool

(** A hash of a block that is the same for two blocks that [equal] accepts, and
    that does not change when the collector moves the block or its subterms:
    [ShareCommon.Internal.Object.hash]. *)
val hash : Lean_value.t -> int
