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

(*= OxCaml-Written-By: ai:fable-5.2
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

@@ portable

(** What the code running in each thread is doing, for [Lean_task]. The state is
    kept for each thread, since the threads of a domain ([Thread]) run different
    code. Part of it belongs to the thread: whether it is a worker of the pool,
    and whether it is counted as asleep. The rest belongs to the task that the
    thread is running: the task itself, its redirected streams, and the number
    of references, thunks and locks that it holds. A task in a fiber may move
    from one domain to another at each wait, and that part of the state moves
    with it ([suspended], [slice]). *)

open Lean_task_cell

(** The task being run, if any. *)
val current : unit -> cell option

(** Sets the task being run. [None] records that no task is being run. *)
val set_current : cell option -> unit

(** Sets the task being run and returns the previous one. *)
val exchange_current : cell option -> cell option

(** The streams redirected by the code running in this thread. *)
val streams : unit -> streams

(** Sets the streams redirected by the code running in this thread. *)
val set_streams : streams -> unit

(** Whether the code running in the thread can be suspended when it waits. *)
val in_fiber : unit -> bool

(** Whether the thread is a worker of the pool: the thread on which a domain of
    the pool started. *)
val in_pool : unit -> bool

(** Records that the thread is a worker of the pool. *)
val enter_pool : unit -> unit

(** Whether the thread is the one on which a domain created for dedicated tasks
    started. *)
val dedicated : unit -> bool

(** Records that the thread runs the dedicated tasks of its domain. *)
val set_dedicated : unit -> unit

(** Records that the thread, which is not a worker, is counted as asleep in a
    wait. Returns whether it was already counted. *)
val fall_asleep : unit -> bool

(** Records that the thread is no longer counted as asleep. *)
val wake_up : unit -> unit

(** The number of references, thunks and locks held by the code running in this
    thread: references taken and not yet put back, thunks being forced, and
    locks of [Lean_sync] that are held or requested. The count belongs to the
    running task, and moves with a task that is removed from the domain.

    The count exists because a thread that waits for a task runs the synchronous
    callbacks of dropped promises on its own stack. A wait inside
    [IO.Ref.modify], or while a thunk is being forced, could therefore run a
    callback that needs the same reference or thunk. That callback would wait
    indefinitely for its own caller (see the test [Refwait]). Lean has no such
    wait, as it resolves a dropped promise at the point where it is dropped.
    While the count is not zero, a wait leaves those callbacks to an idle
    worker, to a wait that holds nothing or to the end of the program. *)
val held : unit -> int

(** Adds one to the count returned by [held]. *)
val hold : unit -> unit

(** Subtracts one from the count returned by [held], unless it is zero. *)
val release : unit -> unit

(** Runs the function, which starts or resumes a fiber. If the first argument is
    a suspended task, the state that belongs to it replaces that of this thread
    while the function runs. For a new task, the function runs with no
    redirected streams. *)
val slice : suspended option -> (unit -> unit) -> unit

(** Runs the function without the redirected streams of the caller, since a new
    task starts with none, even when it runs on the stack of a task that waits
    for it. The streams are then restored for the code running at that point,
    which may be in another domain. *)
val without_streams : (unit -> 'a) -> 'a

(** The task that the fiber of this thread was running, which has just been
    suspended as the given continuation. [priority] is the priority of the queue
    in which the task waits when it is resumed. *)
val suspended :
  (unit, unit) Effect.Deep.continuation -> priority:int -> suspended
