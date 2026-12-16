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

(** Lean's references ([ST.Ref], [IO.Ref]).

    A reference that one domain can reach is read and written directly. One that
    is shared (see [Lean_share]) follows the protocol of Lean's runtime: [take]
    empties it atomically, and every other operation waits while it is empty, so
    that [take] followed by [put], which is how Lean implements [modify], is
    atomic. Whatever is written to a shared reference is shared first. *)

[@@@alert "-unstable"]

type t =
  { mutable mark : Lean_mark.t; [@warning "-unused-field"]
        (** The first field, where [Lean_share] looks for it, and sets it. *)
    mutable value : Obj.t [@atomic]
        (** [taken] while a shared reference is empty. *)
  }

let taken = Obj.repr Lean_mark.nothing

let[@inline] is_shared t = t.mark == Lean_mark.ref_shared

type _ Effect.t +=
  | Yield : unit Effect.t
        (** Performed by a task of the pool ([Lean_task]) that waits for what
            another task is doing, with no way to be told when it is done: the
            other task may itself be waiting for its turn in the pool. *)

(** Waits a little for another task, the more the longer it has waited. *)
let pause spins =
  if spins < 1000
  then Domain.cpu_relax ()
  else
    match (Effect.perform [@alert "-unsafe_effects"]) Yield with
    | () -> ()
    | exception Effect.Unhandled Yield -> Unix.sleepf 0.000_05

let make value = { mark = Lean_mark.ref_local; value }

let rec get_shared t spins =
  let value = Atomic.Loc.get [%atomic.loc t.value] in
  if value != taken
  then value
  else (
    pause spins;
    get_shared t (spins + 1))

let rec take_shared t spins =
  let value = Atomic.Loc.exchange [%atomic.loc t.value] taken in
  if value != taken
  then value
  else (
    pause spins;
    take_shared t (spins + 1))

let rec swap_shared t value spins =
  let old = Atomic.Loc.get [%atomic.loc t.value] in
  if old != taken && Atomic.Loc.compare_and_set [%atomic.loc t.value] old value
  then old
  else (
    pause spins;
    swap_shared t value (spins + 1))

let[@inline] get t =
  if is_shared t then get_shared t 0 else Atomic.Loc.get [%atomic.loc t.value]

(** There is no ownership to take from a reference that is not shared. *)
let[@inline] take t =
  if is_shared t then take_shared t 0 else Atomic.Loc.get [%atomic.loc t.value]

let[@inline] put t value =
  if is_shared t then Lean_share.share_value value;
  Atomic.Loc.set [%atomic.loc t.value] value

let[@inline] swap t value =
  if is_shared t
  then (
    Lean_share.share_value value;
    swap_shared t value 0)
  else Atomic.Loc.exchange [%atomic.loc t.value] value
