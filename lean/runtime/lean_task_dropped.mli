(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

(** Finding the promises that the program has dropped, for [Lean_task]. Lean
    resolves a dropped promise to [none] when its reference count reaches zero.
    Here a collection finds that the promise is unreachable.

    The finaliser of a promise runs wherever its domain happens to allocate or
    poll, possibly with locks held, so it only records the task of the promise
    ([drop]). The next domain to reach a point where tasks may be finished
    resolves the promise ([Lean_task_pool.drain_dropped]). *)

open Lean_task_cell

(** Records the task of a promise that has been dropped. *)
val drop : cell -> unit

(** Whether [drop] has recorded a task that [take_dropped] has not returned. *)
val has_dropped : unit -> bool

(** Removes the recorded tasks and returns them, the first recorded first. *)
val take_dropped : unit -> cell list

(** The number of dropped promises that have been resolved to [none]. A promise
    is counted only once the tasks that its resolution allows to continue can be
    seen to be running or queued. [Lean_task.finalize] relies on this. *)
val dropped_resolved : int Atomic.t

(** The number of domains currently resolving dropped promises. *)
val draining : int Atomic.t

(** The number of workers among the domains counted by [draining]. In Lean, the
    callbacks on a dropped promise run in the thread that drops it, and so
    occupy no worker of the pool. A worker that runs them is therefore not
    counted against [Lean_task_scheduler.max_workers]. A task that a callback
    starts and then polls for can thus run, even if the pool has a single
    worker. *)
val resolving : int Atomic.t

(** How many promises have not been resolved. *)
val unresolved : int Atomic.t

(** [register promise registration] records a new promise, which may be dropped
    before it is resolved, with its entry. *)
val register : Obj.t -> registration -> unit

(** Runs a full collection. Afterwards, the promises that it found unreachable
    have been recorded as by [drop], and the handles of [Lean_handle] that it
    found unreachable are closed, or will be closed when the domains that
    created them poll. The sleeping domains are woken so that they do so. *)
val collect : unit -> unit

(** Calls [collect ()] unless a collection is running or ended recently
    ([Lean_collect.collect_if_due]). Returns whether a collection was run. *)
val collect_if_due : unit -> bool

(** As [collect_if_due], for a domain waiting for something that only a dropped
    promise can bring about. The interval is a hundredth of a second at first,
    and is doubled each time up to a second, for the whole program, until a
    collection finds a dropped promise. Every wait goes through this function. A
    program with no unresolved promise has none to find, and never collects
    here. Returns whether a collection was run. *)
val collect_for_promises : unit -> bool

(** Resets the interval of [collect_for_promises] to a hundredth of a second. *)
val restart_waits : unit -> unit
