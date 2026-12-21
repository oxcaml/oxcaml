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
    a [put], which is how Lean implements [modify], is therefore atomic.

    Lean's runtime reads and writes a reference directly while only one thread
    can reach it, which it knows from a mark in the header of the reference.
    There is no such mark here (see [Lean_task_cell.value]). Lean's [take] also
    removes the value from the reference. Here the value stays in the reference,
    which records the code that has claimed it. Two differences follow.

    The first concerns code that reads, takes or swaps a reference that it has
    itself taken. Only Lean code that uses the unsafe [ST.Ref.take] does so. If
    no other thread can reach the reference, Lean ends the program with the
    internal panic "null reference read". Otherwise the thread waits
    indefinitely. Here the [take] is cancelled, as described below.

    The second concerns an OxCaml exception, which Lean does not have. An OxCaml
    function that Lean code calls inside a [modify] can raise one, which leaves
    the Lean code between the [take] and the [put]. Nothing would then release
    the reference. The reference therefore records the extent of the code that
    took it ([Lean_task.extent]), and its thread. That code can no longer reach
    its [put] if its extent has ended: it was a task. The same holds if it is
    the code that now finds the reference claimed: the caller of the Lean code
    caught the exception, and has gone on to use the reference. In both cases
    the [take] is cancelled ([reclaim]): the reference is released, and contains
    the value that it had before the [take]. An operation by any other code
    waits. That includes another thread of the same domain, which shares the
    extent of the domain.

    The code that finds a reference claimed by itself is not always past an
    exception. It may still be inside the [modify]: the function passed to
    [modify] has used the reference, or has performed an effect whose handler
    uses it. The runtime cannot tell the two apart, and cancels the [take] in
    both. A [put] by code that does not hold the reference therefore stores
    nothing and raises [Failure], so that a [modify] that was cancelled cannot
    replace what other code has stored since. The same holds for a [put] without
    a [take], and for a [put] by code other than the code that called [take],
    where Lean stores the value. *)

(* Identifies the system thread that runs the calling code (see
   [lean_platform.c]). *)
external current_thread : unit -> int @@ portable
  = "lean_current_thread"
[@@noalloc]

type t =
  { mark : Lean_mark.t; [@warning "-unused-field"]
        (** The first field, where [Lean_block.classify] looks for the mark. *)
    mutable value : Lean_value.t;
        (* Written only by the code that has claimed the reference. A read that
           is not synchronised with that write returns the value before it or
           the value after it. *)
    mutable claimed : Lean_task.extent; [@atomic]
        (* [free], [swapping], or the extent of the code that called [take] and
           has not yet called [put]. *)
    mutable thread : int
        (* The thread of that code, or [no_thread]. Written by that code once it
           has claimed the reference, and reset by [put] before the reference is
           released. Only that code finds its own thread here. *)
  }

(* The reference is not claimed. *)
let free = Lean_task.new_extent ()

(* The reference is claimed for the duration of a [swap], which runs no other
   code and so always releases it. *)
let swapping = Lean_task.new_extent ()

(* Differs from every result of [current_thread]. *)
let no_thread = -1

let make value =
  { mark = Lean_mark.reference; value; claimed = free; thread = no_thread }

(* Whether the calling code is the code that claimed [t] with the extent [by]. A
   task is run by one thread at a time, and may continue on the thread of
   another domain after it has waited. *)
let own t by =
  by == Lean_task.extent ()
  && (Lean_task.of_task by || t.thread = current_thread ())

(* Whether the code that has claimed [t] with the extent [by] can no longer
   release it. *)
let abandoned t by = own t by || Lean_task.ended by

(* Whether a claimed reference is worth trying again: it has been released, or
   [reclaim] can release it. *)
let ready t () =
  let by = Atomic.Loc.get [%atomic.loc t.claimed] in
  by == free || abandoned t by

(* Cancels the [take] for which [t] is claimed, if the code that called it can
   no longer call [put]. The extent of that code never claims a reference again,
   unless it is that of the calling code. A later claim therefore cannot be
   mistaken for this one. *)
let reclaim t =
  let by = Atomic.Loc.get [%atomic.loc t.claimed] in
  if by != free
  then
    let own = own t by in
    if own || Lean_task.ended by
    then (
      if own then t.thread <- no_thread;
      if Atomic.Loc.compare_and_set [%atomic.loc t.claimed] by free && own
      then
        (* The calling code no longer holds the reference that it took. *)
        Lean_task.release ())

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
  claim t (Lean_task.hold ());
  t.thread <- current_thread ();
  t.value

(* The calling code does not hold the reference that it gives back. *)
let[@inline never] not_taken () =
  failwith
    "ST.Ref.put: the calling code has not taken the reference, or has used it \
     since it took it"

(* Only the code that holds the reference writes to it. If [reclaim] has
   cancelled the [take] of the calling code, other code may have used the
   reference since, and may hold it now. The value is then not stored, since it
   would replace what that code has stored, or release what it holds. *)
let[@inline] put t value =
  if own t (Atomic.Loc.get [%atomic.loc t.claimed])
  then (
    t.value <- value;
    t.thread <- no_thread;
    Atomic.Loc.set [%atomic.loc t.claimed] free;
    Lean_task.release ())
  else not_taken ()

let[@inline] swap t value =
  claim t swapping;
  let old = t.value in
  t.value <- value;
  Atomic.Loc.set [%atomic.loc t.claimed] free;
  old
