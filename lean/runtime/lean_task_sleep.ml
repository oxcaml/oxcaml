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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(* The C functions use the constructors as indices, in the order of their
   declaration (see [lean_sleep_stubs.c]). *)
type place =
  | Pool
  | Done

(* The domain is in a blocking section while it waits for the mutex, so that the
   other domains can collect in the meantime (see [lean_sleep_stubs.c]). *)
external lock : place -> unit @@ portable = "lean_sleep_lock"

external unlock : place -> unit @@ portable = "lean_sleep_unlock"

external wait : place -> int -> unit @@ portable = "lean_sleep_wait"

external signal : place -> unit @@ portable = "lean_sleep_signal"

external broadcast : place -> unit @@ portable = "lean_sleep_broadcast"

external reraise : exn -> 'a @@ portable = "%reraise"

(* Written as [Mutex.protect] is. The function is not inlined, so that the
   optimiser cannot move code that polls, such as an allocation, to a point
   where the mutex is held. [unlock] does not poll. *)
let[@inline never] with_lock place f =
  lock place;
  match f () with
  | result ->
    unlock place;
    result
  | exception exn ->
    unlock place;
    reraise exn

(* A state is always changed first. The domains that may be waiting for the
   change are then woken with the mutex held. Those domains check, with the
   mutex held, that they have not been woken before they sleep. A worker checks
   the state of the scheduler. A domain that sleeps in [Done] waits for an
   arbitrary condition, so it checks a count of the wakes instead ([wakes]). *)

(* How many domains are, or are about to be, asleep in [Done]. *)
let waiters = Atomic.make 0

(* Counts the times that the domains asleep in [Done] have been woken. A domain
   reads the count before it evaluates the condition that it waits for. If the
   count has changed by the time the domain holds the mutex, the condition may
   have changed too, and the domain does not sleep. *)
let wakes = Atomic.make 0

let wake_worker () = with_lock Pool (fun () -> signal Pool)

let wake_workers () = with_lock Pool (fun () -> broadcast Pool)

let wake_waiters () =
  if Atomic.get waiters > 0
  then (
    Atomic.incr wakes;
    with_lock Done (fun () -> broadcast Done))

let collection_count = Atomic.make 0

let collections () = Atomic.get collection_count

let collected () =
  Atomic.incr collection_count;
  wake_workers ();
  wake_waiters ()

(* Sleeps in [Done] for at most [nanos] nanoseconds, or until woken if [nanos]
   is negative. Does not sleep if the domains asleep there have been woken since
   [ticket] was read from [wakes], or if a collection has run since [seen] was
   read from [collection_count]. *)
let sleep_unless_woken ~ticket ~seen nanos =
  with_lock Done (fun () ->
      if
        Int.equal (Atomic.get wakes) ticket
        && Int.equal (Atomic.get collection_count) seen
      then wait Done nanos)

let sleep_until ?nanos finished =
  let deadline = Option.map (fun nanos -> Lean_backoff.now () + nanos) nanos in
  Atomic.incr waiters;
  let rec sleep () =
    let seen = Atomic.get collection_count in
    Sys.poll_actions ();
    let ticket = Atomic.get wakes in
    let finished = finished () in
    (* How long to sleep. 0 means not at all, and -1 means until woken. *)
    let left =
      match deadline with
      | None -> -1
      | Some deadline -> Int.max 0 (deadline - Lean_backoff.now ())
    in
    if (not finished) && left <> 0 then sleep_unless_woken ~ticket ~seen left;
    let over =
      match deadline with
      | None -> false
      | Some deadline -> Lean_backoff.now () >= deadline
    in
    if not (finished || over) then sleep ()
  in
  sleep ();
  Atomic.decr waiters
