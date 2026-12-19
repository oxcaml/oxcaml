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
    reference shared between threads. [take] empties the reference atomically,
    and [get], [take] and [swap] wait while it is empty. A [take] followed by a
    [put], which is how Lean implements [modify], is therefore atomic.

    Lean's runtime reads and writes a reference directly while only one thread
    can reach it, which it knows from a mark in the header of the reference.
    There is no such mark here (see [Lean_share]). One difference follows. Lean
    ends the program with the internal panic "null reference read" when a
    reference that only one thread can reach is read, taken or swapped while it
    is empty. Here the operation waits, as it does in Lean for a shared
    reference. Only a task that empties a reference with the unsafe
    [ST.Ref.take], and uses the reference again before the [put], can observe
    the difference. *)

[@@@alert "-unstable"]

type t =
  { mark : Lean_mark.t; [@warning "-unused-field"]
        (** The first field, where [Lean_copy] and [Lean_share_common] look for
            the mark. *)
    mutable value : Lean_value.t [@atomic]
        (** [taken] while the reference is empty, between a [take] and its
            [put]. *)
  }

let taken = Lean_value.unsafe_from_obj (Obj.repr Lean_mark.nothing)

type _ Effect.t +=
  | Yield : unit Effect.t
        (** Performed by a task of the pool ([Lean_task]) that is waiting for
            another task to finish an operation, and cannot be notified when it
            has. The other task may be waiting for its turn in the pool. *)

(** How a domain waits for [ready ()] when no handler of [Yield] can suspend its
    task. [Lean_task] replaces this function so that a worker of its pool
    informs the pool that it is blocked while it waits. *)
let rec sleep_until ready =
  if not (ready ())
  then (
    Unix.sleepf 0.000_05;
    sleep_until ready)

let spinner = Atomic.make sleep_until

let set_spinner spin = Atomic.set spinner spin

(** Waits briefly for another task, for longer the longer the caller has already
    waited. If there is no task to yield, waits until [ready ()]. *)
let pause spins ~ready =
  if spins < 1000
  then Domain.cpu_relax ()
  else
    match (Effect.perform [@alert "-unsafe_effects"]) Yield with
    | () -> ()
    | exception Effect.Unhandled Yield -> (Atomic.get spinner) ready

let make value = { mark = Lean_mark.reference; value }

(** The number of references and thunks held by the code running in this domain:
    references taken and not yet put back, and thunks being forced. [Lean_task]
    gives the count to the running task, and moves it with a task that it
    removes from the domain.

    The count exists because a domain that waits for a task runs the synchronous
    callbacks of dropped promises on its own stack. A wait inside
    [IO.Ref.modify], or while a thunk is being forced, could therefore run a
    callback that needs the same reference or thunk. That callback would wait
    indefinitely for its own caller (see the test [Refwait]). Lean has no such
    wait, as it resolves a dropped promise at the point where it is dropped.
    While the count is not zero, a wait leaves those callbacks to an idle
    worker, to a wait that holds nothing or to the end of the program.

    The count has a cost, which should be removed. Every [take] and [put] looks
    up the state of the domain and updates the count, as does every forcing of a
    thunk. This includes every [modify] and [modifyGet] of a reference. A [take]
    and [put] of a reference in a loop takes 8.9 ns instead of 4.4 ns. The count
    is also only as accurate as the pairing of [take] with [put]. Code that
    takes a reference and never puts it back leaves the count raised, and waits
    on that domain then run no callbacks. *)
type holding = { mutable count : int [@atomic] }

let holding_key = Domain.Safe.DLS.new_key (fun () -> { count = 0 })

let[@inline] holding () = Domain.Safe.DLS.get holding_key

let held () = Atomic.Loc.get [%atomic.loc (holding ()).count]

let set_held count = Atomic.Loc.set [%atomic.loc (holding ()).count] count

let hold () = Atomic.Loc.incr [%atomic.loc (holding ()).count]

let release () =
  let holding = holding () in
  if Atomic.Loc.get [%atomic.loc holding.count] > 0
  then Atomic.Loc.decr [%atomic.loc holding.count]

(** Whether an empty reference is worth trying again. *)
let filled t () = Atomic.Loc.get [%atomic.loc t.value] != taken

(* [get], [take] and [swap] make their first attempt inline. If it fails, the
   functions below repeat it after each pause. [spins] is the number of earlier
   pauses. *)

let rec retry_get t spins =
  pause spins ~ready:(filled t);
  let value = Atomic.Loc.get [%atomic.loc t.value] in
  if value != taken then value else retry_get t (spins + 1)

let rec retry_take t spins =
  pause spins ~ready:(filled t);
  let value = Atomic.Loc.exchange [%atomic.loc t.value] taken in
  if value != taken then value else retry_take t (spins + 1)

let rec retry_swap t value spins =
  pause spins ~ready:(filled t);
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
  hold ();
  value

let[@inline] put t value =
  Atomic.Loc.set [%atomic.loc t.value] value;
  release ()

(** The write fails if another domain has written to the reference since it was
    read. *)
let[@inline] swap t value =
  let old = Atomic.Loc.get [%atomic.loc t.value] in
  if old != taken && Atomic.Loc.compare_and_set [%atomic.loc t.value] old value
  then old
  else retry_swap t value 0
