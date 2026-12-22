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

(** Lean's references ([ST.Ref], [IO.Ref]). Every reference is read and written
    atomically, so several domains may use it at once. *)

(** A Lean reference: an [ST.Ref], and so an [IO.Ref]. *)
type t

(** Creates a reference that contains the value: [ST.Prim.mkRef]. *)
val make : Lean_value.t -> t @@ portable

(** The value of the reference: [ST.Prim.Ref.get]. *)
val get : t -> Lean_value.t

(** The value of the reference, which is claimed until [put] releases it:
    [ST.Prim.Ref.take]. Until then, [get], [take] and [swap] wait, including
    those of the code that called [take]. Lean ends the program with the
    internal panic "null reference read" when code uses a reference that it has
    itself taken, if no other thread can reach the reference. The [take] is
    cancelled, and the reference released with the value that it had, only
    where the code that called [take] is known to have stopped: an exception
    has ended its task, or its thread has started to run the exit functions of
    its domain. An OxCaml exception that leaves a [modify] of the reference
    outside any task therefore leaves the reference claimed. *)
val take : t -> Lean_value.t

(** Sets the value of the reference and releases it, without waiting:
    [ST.Prim.Ref.put]. This is how a reference is given back after a [take]. As
    in Lean, the value is stored whether or not the calling code has taken the
    reference. *)
val put : t -> Lean_value.t -> unit @@ portable

(** Replaces the value of the reference and returns the old one:
    [ST.Prim.Ref.swap]. *)
val swap : t -> Lean_value.t -> Lean_value.t
