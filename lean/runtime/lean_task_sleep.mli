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

@@ portable

(** The places where the domains of the task pool sleep ([Lean_task]). Each
    place is a mutex and a condition variable, like [Mutex] and [Condition],
    with a wait that can time out, which [Condition] does not provide. *)

(** A place to sleep. *)
type place : immutable_data

(** Where the workers with nothing to run sleep. *)
val pool : place

(** Where the domains waiting for a task to finish, or for the pool to become
    quiet, sleep. *)
val done_ : place

(** [with_lock place f] runs [f ()] with the mutex of [place] held. The mutex is
    released when [f] returns or raises an exception.

    [f] must not poll, which rules out any allocation. A signal handler or a
    finaliser of the host, which runs at a poll, may finish a task. Finishing a
    task wakes the domains asleep in [done_], and so needs the mutex. *)
val with_lock : place -> (unit -> 'a) -> 'a

(** Waits until woken, or until the given number of nanoseconds has passed. A
    negative number means no time limit. To be called with the mutex held
    ([with_lock]). The mutex is released during the wait. No signal handler
    runs when the wait begins. *)
val wait : place -> int -> unit

(** Wakes one of the domains asleep in the place. To be called with the mutex
    held. *)
val signal : place -> unit

(** Wakes all the domains asleep in the place. To be called with the mutex held.
*)
val broadcast : place -> unit
