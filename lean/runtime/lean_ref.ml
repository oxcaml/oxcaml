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

    Every reference follows the protocol that Lean's runtime uses for a
    reference shared between threads. [take] claims the reference atomically,
    and [get], [take] and [swap] wait while it is claimed. A [take] followed by
    a [put], which is how Lean implements [modify], is therefore atomic. [put]
    stores the value and releases the reference, whichever code calls it.

    Lean's runtime reads and writes a reference directly while only one thread
    can reach it, which it knows from a mark in the header of the reference.
    There is no such mark here (see [Lean_task_cell.value]). One difference
    follows. Lean ends the program with the internal panic "null reference read"
    when a reference that only one thread can reach is read, taken or swapped
    while it is taken. Here the operation waits, as it does in Lean for a shared
    reference. Only code that uses a reference that it has itself taken can
    observe the difference: Lean code that calls the unsafe [ST.Ref.take], or an
    OxCaml function that uses the reference to which [modify] applies it.

    Lean's [take] also removes the value from the reference. Here the value
    stays in the reference, which records the extent of the code that has
    claimed it ([Lean_task.extent]). The reason is an OxCaml exception, which
    Lean does not have. An OxCaml function that Lean code calls inside a
    [modify] can raise one, which leaves the Lean code between the [take] and
    the [put]. The claim is cancelled where the runtime knows that the code that
    made it has stopped ([Lean_task.ended]): an exception has ended the task
    that made the claim, or the thread that made it outside any task has started
    to run the exit functions of its domain. The reference is then released, and
    contains the value that it had before the [take].

    A claim is cancelled in no other case. When code that is not in a task
    catches the exception, the reference stays claimed until the thread that
    made the claim ends its domain. Nothing distinguishes that code from code
    that is still inside the [modify], whose [put] would replace whatever had
    been stored after a cancellation. Until then every [get], [take] and [swap]
    of the reference waits, in that thread as in any other. *)

type t =
  { mark : Lean_mark.t; [@warning "-unused-field"]
        (** The first field, where [Lean_block.classify] looks for the mark. *)
    mutable value : Lean_value.t;
        (* Written by [put], and by [swap] while it has claimed the reference. A
           read that is not synchronised with that write returns the value
           before it or the value after it. *)
    mutable claimed : Lean_task.extent [@atomic]
        (* [free], [swapping], or the extent of the code that called [take], if
           [put] has not been called since. *)
  }

(* The reference is not claimed. *)
let free = Lean_task.new_extent ()

(* The reference is claimed for the duration of a [swap], which runs no other
   code and so always releases it. *)
let swapping = Lean_task.new_extent ()

let make value = { mark = Lean_mark.reference; value; claimed = free }

(* Whether a claimed reference is worth trying again: it has been released, or
   [reclaim] can release it. *)
let ready t () =
  let by = Atomic.Loc.get [%atomic.loc t.claimed] in
  by == free || Lean_task.ended by

(* Cancels the [take] for which [t] is claimed, if the code that called it has
   stopped and so cannot call [put]. The reference still contains the value that
   it had before that [take]. An extent that has ended never claims a reference
   again, so a later claim cannot be mistaken for this one. *)
let reclaim t =
  let by = Atomic.Loc.get [%atomic.loc t.claimed] in
  if Lean_task.ended by
  then
    ignore (Atomic.Loc.compare_and_set [%atomic.loc t.claimed] by free : bool)

(* [get], [take] and [swap] make their first attempt inline. If it fails, the
   functions below repeat it after each pause. [spins] is the number of earlier
   pauses. *)

let rec retry_get t spins =
  reclaim t;
  if Atomic.Loc.get [%atomic.loc t.claimed] == free
  then t.value
  else (
    Lean_task.pause spins ~ready:(ready t);
    retry_get t (spins + 1))

let rec retry_claim t by spins =
  reclaim t;
  if not (Atomic.Loc.compare_and_set [%atomic.loc t.claimed] free by)
  then (
    Lean_task.pause spins ~ready:(ready t);
    retry_claim t by (spins + 1))

(* The reference is read after the test. If it is claimed in between, the value
   read is either the one that it had before the claim or one that the claimant
   has written. Both are values that the reference had while [get] ran. *)
let[@inline] get t =
  if Atomic.Loc.get [%atomic.loc t.claimed] == free
  then t.value
  else retry_get t 0

let[@inline] claim t by =
  if not (Atomic.Loc.compare_and_set [%atomic.loc t.claimed] free by)
  then retry_claim t by 0

(* The reference counts as held from before the claim, as a lock does
   ([Lean_sync.lock]). *)
let[@inline] take t =
  claim t (Lean_task.hold_in_extent ());
  t.value

(* As in Lean, nothing is checked: neither that the reference is taken, nor that
   the calling code took it. Lean code that calls the unsafe [ST.Ref.take] may
   leave the [put] to other code. *)
let[@inline] put t value =
  t.value <- value;
  Atomic.Loc.set [%atomic.loc t.claimed] free;
  Lean_task.release ()

let[@inline] swap t value =
  claim t swapping;
  let old = t.value in
  t.value <- value;
  Atomic.Loc.set [%atomic.loc t.claimed] free;
  old
