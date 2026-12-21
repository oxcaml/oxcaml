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

(** What the code running in each domain is doing, for [Lean_task]. Part of this
    state belongs to the domain. The rest belongs to the task that the domain is
    running: the task itself, its redirected streams, its extent, and the number
    of references and thunks that it holds. A task in a fiber may move from one
    domain to another at each wait, and that part of the state moves with it
    ([suspended], [slice]). *)

open Lean_task_cell

(** The task being run, if any. *)
val current : unit -> cell option

val set_current : cell option -> unit

(** Sets the task being run and returns the previous one. *)
val exchange_current : cell option -> cell option

(** The streams redirected by the code running in this domain. *)
val streams : unit -> streams

val set_streams : streams -> unit

(** Whether the code running in the domain can be suspended when it waits. *)
val in_fiber : unit -> bool

(** Whether the domain is a worker of the pool. *)
val in_pool : unit -> bool

(** Records that the domain is a worker of the pool. *)
val enter_pool : unit -> unit

(** Whether the domain was created for dedicated tasks. *)
val dedicated : unit -> bool

(** Records that the domain was created for dedicated tasks. *)
val set_dedicated : unit -> unit

(** Records that the domain, which is not a worker, is counted as asleep in a
    wait. Returns whether it was already counted. *)
val fall_asleep : unit -> bool

(** Records that the domain is no longer counted as asleep. *)
val wake_up : unit -> unit

(** The number of references and thunks held by the code running in this domain:
    references taken and not yet put back, and thunks being forced. The count
    belongs to the running task, and moves with a task that is removed from the
    domain.

    The count exists because a domain that waits for a task runs the synchronous
    callbacks of dropped promises on its own stack. A wait inside
    [IO.Ref.modify], or while a thunk is being forced, could therefore run a
    callback that needs the same reference or thunk. That callback would wait
    indefinitely for its own caller (see the test [Refwait]). Lean has no such
    wait, as it resolves a dropped promise at the point where it is dropped.
    While the count is not zero, a wait leaves those callbacks to an idle
    worker, to a wait that holds nothing or to the end of the program. *)
val held : unit -> int

(** Sets the count returned by [held]. *)
val set_held : int -> unit

(** Adds one to the count returned by [held]. Returns [extent ()]. *)
val hold : unit -> extent

(** Subtracts one from the count returned by [held], unless it is zero. *)
val release : unit -> unit

(** The extent of the code running in this domain: that of the running task, or
    that of the domain if it is running no task. *)
val extent : unit -> extent

(** Starts a new extent, for a task that starts. Returns the extent that it
    replaces, which the caller must give to [leave_extent] when the task
    ends. *)
val enter_extent : unit -> extent

(** Ends the extent of the code running in this domain, and makes [outer] the
    extent of that code. *)
val leave_extent : extent -> unit

(** Runs the function, which starts or resumes a fiber. If the first argument is
    a suspended task, the state that belongs to it replaces that of this domain
    while the function runs. For a new task, the function runs with no
    redirected streams. *)
val slice : suspended option -> (unit -> unit) -> unit

(** Runs the function without the redirected streams of the caller, since a new
    task starts with none, even when it runs on the stack of a task that waits
    for it. The streams are then restored for the code running at that point,
    which may be in another domain. *)
val without_streams : (unit -> 'a) -> 'a

(** The task that the fiber of this domain was running, which has just been
    suspended as the given continuation. [priority] is the priority of the queue
    in which the task waits when it is resumed. *)
val suspended :
  (unit, unit) Effect.Deep.continuation -> priority:int -> suspended
