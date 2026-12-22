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

(** Lean's tasks, run by a pool of domains, and promises. The values passed to a
    task (a closure, the task on which it depends, the value of a promise) may
    be used by several domains at once: see [Lean_task_cell.value]. *)

(** A Lean [Task] whose value has type ['a]. *)
type 'a t

(** Allows tasks to run in parallel. Until this is called, a task runs in the
    domain that creates it. The workers of the pool are created on demand, when
    tasks are queued for them. *)
val init : unit -> unit

(** Waits for the queued and running tasks to finish. If there are tasks,
    workers or unresolved promises when it is called, [check_canceled] returns
    [true] in every task from then on. The pool is not shut down: a task created
    after this function returns still runs in the pool. This function is called
    when the program exits. *)
val finalize : unit -> unit @@ portable

(** Converts a Lean [Task.Priority] to the priority used by this module.
    Priorities 0 to 8 select a queue of the pool, with 8 the most urgent.
    Priority 9 requests a dedicated domain. The priorities given to [spawn],
    [map] and the other functions below are interpreted in the same way, except
    that a negative priority is treated as 0. *)
val priority_of_nat : Lean_nat.nat -> int @@ portable

(** Returns a task that has finished with the given value: [Task.pure]. *)
val pure : 'a -> 'a t @@ portable

(** Creates a task that runs the function with the given priority: [Task.spawn].
    If there is no pool (before [init]), the function is run immediately, in the
    calling domain. *)
val spawn : (unit -> 'a) -> priority:int -> 'a t @@ portable

(** With [sync], the function is run in the domain where the task that it
    depends on finishes, in turn with the other synchronous tasks that depend on
    that task, the most recently created first. If that task has already
    finished, the function is run immediately, in the calling domain. *)
val map : ('a -> 'b) -> 'a t -> priority:int -> sync:bool -> 'b t

(** The task returned by the function applied to the value of the given task:
    [Task.bind]. The function is applied as for [map]. *)
val bind : 'a t -> ('a -> 'b t) -> priority:int -> sync:bool -> 'b t

(** Like [map], for functions that return [BaseIO] actions. *)
val map_io : ('a -> unit -> 'b) -> 'a t -> priority:int -> sync:bool -> 'b t

(** Like [bind], for functions that return [BaseIO] actions:
    [BaseIO.bindTask]. *)
val bind_io :
  'a t -> ('a -> unit -> 'b t) -> priority:int -> sync:bool -> 'b t

(** Waits for the task to finish, running it in the calling domain if nothing
    has started it and it is neither synchronous nor dedicated. A domain outside
    the pool also runs a dedicated task that is delayed. An exception raised by
    the task is raised again. *)
val get : 'a t -> 'a

(** Returns the value of the first task in the list that has finished, waiting
    for one to finish if none has. *)
val wait_any : 'a t list -> 'a

(** Whether the task has finished, with a value or an exception:
    [IO.hasFinished]. *)
val finished : 'a t -> bool @@ portable

(** The value of a task that has finished with a value. The result is [None]
    for a task that has not finished and for a task that raised an exception.
    For [Lean_copy]. *)
val value : Lean_value.t t -> Lean_value.t option @@ portable

(** Marks the task as cancelled, unless it has finished: [IO.cancel].
    [check_canceled] then returns [true] in the task, which is not stopped. *)
val cancel : 'a t -> unit @@ portable

(** Whether the task being run has been cancelled. *)
val check_canceled : unit -> bool @@ portable

(** The state of the task as an [IO.TaskState]: 0 if it is waiting, 1 if it is
    running, 2 if it has finished. *)
val state : 'a t -> int @@ portable

(** Runs a full collection, which finds the dropped promises, then wakes the
    domains sleeping in this module so that they run the finalisers that the
    collection has left for them. A domain that is blocked elsewhere, for
    example in a system call, only runs its finalisers when it next polls.
    [Lean_handle] does not depend on this for dropped handles, which it closes
    from any domain after a collection. *)
val collect : unit -> unit

(** Calls [collect ()] unless one of the following holds:
    - a collection is running;
    - the last collection ended less than a hundredth of a second ago;
    - the last collection ended less than ten times its duration ago. Its
      duration is the elapsed time or, if longer, the processor time that the
      program used during the collection.

    The collections run by this function, together with those run by domains
    waiting for dropped promises, therefore take at most about a tenth of the
    time, and of one processor, over the whole program, and never overlap.
    [collect] itself is not limited in this way. Returns whether a collection
    was run. *)
val collect_if_due : unit -> bool

(** A Lean [IO.Promise] whose value has type ['a]. *)
type 'a promise

(** Creates an unresolved promise: [IO.Promise.new]. *)
val new_promise : unit -> 'a promise

(** Resolves the promise with the given value: [IO.Promise.resolve]. *)
val resolve : 'a promise -> 'a -> unit @@ portable

(** The task of a promise, whose value is [None] if the promise is dropped
    before it is resolved. *)
val promise_result : 'a promise -> 'a option t @@ portable

(** The time during which a task runs, or during which a thread runs code
    outside any task (see [Lean_task_cell.extent]). *)
type extent : value mod portable contended

(** Records that the code running in this thread holds a reference that it has
    taken and not yet put back, a thunk that it is forcing, or a lock. A wait
    for a task in such code does not run the callbacks of dropped promises,
    since a callback could wait indefinitely for the same reference, thunk or
    lock. The record belongs to the running task. Returns the extent of the
    running code. For [Lean_ref], [Lean_thunk] and [Lean_sync]. *)
val hold : unit -> extent @@ portable

(** Undoes one call of [hold]. Does nothing if there is none to undo. *)
val release : unit -> unit @@ portable

(** The extent of the code running in this thread. *)
val extent : unit -> extent @@ portable

(** An extent in which no code runs, and which never ends. *)
val new_extent : unit -> extent @@ portable

(** Whether the extent is that of a task, which may continue on the thread of
    another domain after it has waited. The extent of the code that a thread
    runs outside any task stays with that thread. *)
val of_task : extent -> bool @@ portable

(** Whether the extent has ended. The code that ran in it can then no longer
    release what it held. *)
val ended : extent -> bool @@ portable

(** Waits briefly for another task to finish an operation on a reference or a
    thunk, for longer the longer the caller has already waited. The first
    argument is the number of previous waits. Where no task can yield, waits
    until [ready ()], which indicates that the caller should try again. For
    [Lean_ref] and [Lean_thunk]. *)
val pause : int -> ready:(unit -> bool) -> unit

(** The standard streams that the running task has redirected. They move with
    the task from one domain to another. [Lean_stream] creates and reads them,
    and only one domain at a time uses them (see [lean_task.ml]). *)
type streams =
  { input : Lean_task_cell.value option;
    output : Lean_task_cell.value option;
    error : Lean_task_cell.value option
  }

(** The streams redirected by the code running in this domain. *)
val streams : unit -> streams @@ portable

(** Sets the streams returned by [streams]. *)
val set_streams : streams -> unit @@ portable
