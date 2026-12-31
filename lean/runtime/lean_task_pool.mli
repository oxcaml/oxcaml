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

(** The pool of domains that runs the tasks of [Lean_task], in the same way as
    the task manager of Lean's runtime runs them.

    The state of the scheduler is a single immutable value
    ([Lean_task_scheduler]), which is replaced atomically. Mutexes and condition
    variables are only used for sleeping ([Lean_task_sleep]).

    A task of the pool runs in a fiber where the stack of a fiber is large
    enough ([init]). When such a task waits, it is removed from its worker
    ([suspend]). The worker continues with other tasks, and any worker resumes
    the suspended task once one of the tasks that it waits for has finished. A
    task may therefore move from one domain to another at each wait. A task that
    runs on the stack of its worker sleeps there instead. *)

open Lean_task_cell

(** Allows tasks to run in parallel. Until this is called, a task runs in the
    domain that starts it. *)
val init : unit -> unit @@ nonportable

(** Whether there is no pool, because none was requested or because the runtime
    allows only one domain (as it does unless OxCaml is configured with
    [--enable-multidomain]). Tasks then run where they are started, as soon as
    they can. *)
val serial : unit -> bool

(** The state of the scheduler. *)
val state : unit -> item Lean_task_scheduler.t

(** [Lean_task.check_canceled] returns [true] in every task from this point. *)
val shut_down : unit -> unit

(** Starts the item by queueing it with its priority (waking or creating a
    worker for it), by giving it a dedicated domain, or by running it
    immediately in the calling domain. *)
val start : item -> unit

(** Runs the task in the calling domain if it can run and nothing else has
    started it. *)
val run : cell -> unit

(** Runs the item in the calling domain. If [fiber], a new task is started in
    its own fiber. *)
val run_item : item -> fiber:bool -> unit

(** Runs the queued items in the calling domain until none is left. *)
val run_queued : unit -> unit

(** [finish cell final] finishes [cell] in the state [final], unless it has
    already finished (as when a promise is resolved twice), and starts the tasks
    that depend on it. *)
val finish : cell -> state -> unit

(** [add_dependent source dependent] carries out [dependent] once [source] has
    finished. *)
val add_dependent : cell -> dependent -> unit

(** Resolves the dropped promises to [none], as Lean does. All the promises
    taken from [Lean_task_dropped] are resolved before anything that depends on
    them is started. A callback on one of them, which may wait or poll for
    another, therefore never finds that other promise taken by this function but
    not yet resolved. Only called where Lean code holds no lock of the runtime
    (see [Lean_task.finalize]). *)
val drain_dropped : unit -> unit

(** Gets a worker of the pool to resolve the dropped promises, for a domain that
    may not resolve them itself. A worker with nothing to run resolves them
    before it takes an item, so an idle worker is woken if there is one.
    Otherwise a worker is created, unless the pool has as many workers as it may
    have. The worker is created however many workers are running tasks, since a
    worker that resolves promises is not counted against the number of workers
    that may run tasks at once. *)
val leave_dropped_to_pool : unit -> unit

(** Suspends the task that the calling fiber is running until one of the given
    tasks has finished. Returns [false], without waiting, if the task cannot be
    suspended, because the caller was called from C, which no effect can cross.
*)
val suspend : cell list -> bool @@ nonportable

(** Suspends the task that the calling fiber is running, which is waiting for
    another task to finish an operation and cannot be notified when it has. The
    task is resumed once the queued items have been taken, whatever their
    priorities, since the task being waited for may be one of them. Returns
    [false], without waiting, if the task cannot be suspended. *)
val yield : unit -> bool @@ nonportable

(** Called when a worker is about to sleep inside a task that does not run in a
    fiber. The pool may run another task in its place, on a new worker if
    necessary. Lean creates threads for this without limit. Here, when no more
    domains can be created, the worker is given an item to run in a fiber
    instead of sleeping, and is not counted as blocked. *)
val worker_blocks : unit -> item option

(** Called when a worker that [worker_blocks] counted as blocked continues. *)
val worker_resumes : unit -> unit

(** Adds the given number, 1 or -1, to the count of dedicated domains whose task
    is not asleep in a wait. *)
val count_dedicated : int -> unit

(** Takes the dedicated task out of the delayed tasks, for the calling domain to
    run. Returns [false] if the task is not delayed, in which case a dedicated
    domain runs it or has run it. *)
val take_delayed : cell -> bool

(** To be called by any domain that may have made the pool quiet. Domains
    waiting for the pool to become quiet, or for a task that now only a dropped
    promise can finish, are notified. *)
val settled : unit -> unit

(** How many domains outside the pool are sleeping in a wait. *)
val outside_waiting : int Atomic.t

(** Incremented when the pool may have become quiet while such a domain is
    asleep. *)
val quiet_epoch : int Atomic.t

(** Whether the main domain is sleeping in a wait or waiting for the tasks at
    the end of the program. In either case it does not resolve a promise while
    it waits. *)
val main_asleep : bool Atomic.t

(** Ends the program because a task has raised [exn]
    ([Lean_exit.uncaught_exception]). Lean code does not raise exceptions, and
    an action that OxCaml code passed to Lean code ends the program itself when
    it raises (see [Lean_value.action0]). The exception therefore came from the
    runtime, from a function that was given to the runtime directly, or from a
    pure function of the client ([Lean_value.unchecked_pure]), which has no
    handler. A task has no state for a failure: the Lean code that gets its
    result has no exception handlers. [what] names the operation that created
    the task. A task that runs out of memory ends the program with an internal
    panic, as in Lean. *)
val report_failure : exn -> what:string -> priority:priority -> 'a
