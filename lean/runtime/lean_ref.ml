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

(* Lean's references ([ST.Ref], [IO.Ref]).

   Every reference follows the protocol that Lean's runtime uses for a reference
   shared between threads. [take] empties the reference atomically, and [get],
   [take] and [swap] wait while it is empty. A [take] followed by a [put], which
   is how Lean implements [modify], is therefore atomic.

   Lean's runtime reads and writes a reference directly unless a mark in the
   header of the reference shows that it might be shared between threads or is
   persistent. There is no such mark here (see [Lean_task_cell.value]). One
   difference follows. Lean ends the program with the internal panic "null
   reference read" when a reference without the mark is read, taken or swapped
   while it is empty. Here the operation waits, as it does in Lean for a marked
   reference. Only a task that empties a reference with the unsafe
   [ST.Ref.take], and uses the reference again before the [put], can observe the
   difference.

   Nothing records which code has emptied a reference, and only a [put] fills it
   again. Other code than the code that called [take] may call that [put]: Lean
   code that calls the unsafe [ST.Ref.take] may leave it to another task. An
   OxCaml function that Lean code applies inside a [modify] can raise an OxCaml
   exception, which Lean code does not catch. The [put] is then never reached,
   and every later [get], [take] and [swap] of the reference waits. While a
   reference is empty, the value that it contained is not reachable from it, as
   in Lean. A promise that only that value kept alive can therefore be found
   dropped during the [modify]. *)

type t =
  { mark : Lean_mark.t; [@warning "-unused-field"]
        (* The first field, where [Lean_block.classify] looks for the mark. *)
    mutable value : Lean_value.t [@atomic]
        (* [taken] while the reference is empty, between a [take] and its
           [put]. *)
  }

(* A block that no Lean value is physically equal to. *)
let taken = Lean_value.unsafe_from_obj (Obj.repr (ref ()))

let make value = { mark = Lean_mark.reference; value }

(* Whether an empty reference is worth trying again. *)
let filled t () = Atomic.Loc.get [%atomic.loc t.value] != taken

(* [get], [take] and [swap] make their first attempt inline. If it fails, the
   functions below repeat it after each pause. [spins] is the number of earlier
   pauses. *)

let rec retry_get t spins =
  Lean_task.pause spins ~ready:(filled t);
  let value = Atomic.Loc.get [%atomic.loc t.value] in
  if value != taken then value else retry_get t (spins + 1)

let rec retry_take t spins =
  Lean_task.pause spins ~ready:(filled t);
  let value = Atomic.Loc.exchange [%atomic.loc t.value] taken in
  if value != taken then value else retry_take t (spins + 1)

let rec retry_swap t value spins =
  Lean_task.pause spins ~ready:(filled t);
  let old = Atomic.Loc.get [%atomic.loc t.value] in
  if old != taken && Atomic.Loc.compare_and_set [%atomic.loc t.value] old value
  then old
  else retry_swap t value (spins + 1)

let[@inline] get t =
  let value = Atomic.Loc.get [%atomic.loc t.value] in
  if value != taken then value else retry_get t 0

let[@inline] take t =
  let value = Atomic.Loc.exchange [%atomic.loc t.value] taken in
  let value = if value != taken then value else retry_take t 0 in
  Lean_task.hold ();
  value

let[@inline] put t value =
  Atomic.Loc.set [%atomic.loc t.value] value;
  Lean_task.release ()

(* The write fails if the value of the reference is no longer the one that was
   read. *)
let[@inline] swap t value =
  let old = Atomic.Loc.get [%atomic.loc t.value] in
  if old != taken && Atomic.Loc.compare_and_set [%atomic.loc t.value] old value
  then old
  else retry_swap t value 0
