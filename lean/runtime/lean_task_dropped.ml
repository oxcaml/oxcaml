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

open Lean_task_cell

let dropped : cell list Atomic.t = Atomic.make []

let rec drop cell =
  let old = Atomic.get dropped in
  if not (Atomic.compare_and_set dropped old (cell :: old)) then drop cell

let has_dropped () =
  match Atomic.get dropped with [] -> false | _ :: _ -> true

let take_dropped () = List.rev (Atomic.exchange dropped [])

let dropped_resolved = Atomic.make 0

let draining = Atomic.make 0

let resolving = Atomic.make 0

let unresolved = Atomic.make 0

(* The promises that may not have been resolved yet. The finaliser of a promise
   is run by the domain that created it, at its next poll, which may be a long
   time away for a sleeping domain. However, once a collection has found a
   promise unreachable, any domain can see that it is ([collect]). A resolved
   promise releases its task immediately, so that the value of the task is not
   kept alive, and is removed from the registry later. *)
let promises : registration Lean_collect.registry =
  Lean_collect.registry ~min_sweep:1000

(* Removes the resolved promises from [promises], and moves those that have been
   found unreachable to [dropped]. Returns the number of unreachable promises
   found. *)
let sweep_promises () =
  let found = ref 0 in
  Lean_collect.sweep promises (fun registration ~reachable ->
      match Atomic.Loc.get [%atomic.loc registration.pending] with
      | None -> false
      | Some task ->
        if finished task
        then false
        else if reachable
        then true
        else (
          drop task;
          incr found;
          false));
  !found

let register (promise : Obj.t) registration =
  if Lean_collect.register promises ~owner:promise registration
  then ignore (sweep_promises () : int)

(* How long after the last collection the next collection for dropped promises
   is due ([collect_for_promises]), for the whole program. *)
let promise_wait = Atomic.make Lean_backoff.first_wait

let restart_waits () = Atomic.set promise_wait Lean_backoff.first_wait

(* What the scheduler does after a collection. The promises that the collection
   found unreachable are moved to [dropped]. The sleeping domains are woken, so
   that they run the finalisers that the collection has left for them. *)
let collected () =
  if sweep_promises () > 0 then restart_waits ();
  Lean_task_sleep.collected ()

let collect () = Lean_collect.collect ~after:collected

let collect_if_due () = Lean_collect.collect_if_due ~after:collected

let collect_for_promises () =
  let wait = Atomic.get promise_wait in
  if
    Atomic.get unresolved > 0
    && Lean_collect.collect_after ~wait ~after:collected
  then (
    ignore
      (Atomic.compare_and_set promise_wait wait (Lean_backoff.next_wait wait)
        : bool);
    true)
  else false
