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

(** Lean's tasks, run by a pool of domains, and promises. What a task is given
    (a closure, the task it depends on, the value of a promise) is shared
    first: see [Lean_share]. *)

type 'a t

(** Lets tasks run in parallel: until then a task runs where it is created.
    The workers of the pool are made when there are tasks for them. *)
val init : unit -> unit

(** Lets the tasks that are queued or running finish, with [check_canceled]
    true in them, and ends the pool for good: it is run when the program
    exits. *)
val finalize : unit -> unit @@ portable

(** The priority that Lean's [Task.Priority] stands for: 0 to 8 for the queues
    of the pool, the highest first, and 9 for a task with a domain of its own.
    A priority given to [spawn], [map] and so on is taken so, a negative one as
    0. *)
val priority_of_nat : Obj.t -> int @@ portable

val pure : 'a -> 'a t @@ portable

val spawn : (unit -> 'a) -> priority:int -> 'a t @@ portable

(** With [sync], the function runs where the task that it waits for finishes,
    in turn with the other synchronous tasks that wait for it, the last made
    first; if that task has finished already, it runs here and now. *)
val map : ('a -> 'b) -> 'a t -> priority:int -> sync:bool -> 'b t

val bind : 'a t -> ('a -> 'b t) -> priority:int -> sync:bool -> 'b t

(** The same for functions that return [BaseIO] actions. *)
val map_io : ('a -> unit -> 'b) -> 'a t -> priority:int -> sync:bool -> 'b t

val bind_io :
  'a t -> ('a -> unit -> 'b t) -> priority:int -> sync:bool -> 'b t

(** Waits for the task, running it here if nothing has started it and it is
    not synchronous. An exception that the task raised is raised again. *)
val get : 'a t -> 'a

(** The value of the first of the tasks that has finished, waiting for one if
    need be. *)
val wait_any : 'a t list -> 'a

val finished : 'a t -> bool @@ portable

(** The value of a task that has finished, for [Lean_copy]. *)
val result : Obj.t t -> Obj.t @@ portable

val cancel : 'a t -> unit @@ portable

(** Whether the task being run has been cancelled. *)
val check_canceled : unit -> bool @@ portable

(** [IO.TaskState]: 0 if the task waits, 1 if it runs, 2 if it has finished. *)
val state : 'a t -> int @@ portable

(** To be called where a program may poll for a promise to be dropped instead
    of waiting for it ([IO.sleep]): while some promise has not been resolved,
    collects as a domain that waits does, after a hundredth of a second, then
    twice as long each time, up to a second, until a collection finds a
    dropped promise. [state] does the same for a task that has not finished,
    once it has read its state. *)
val polled : unit -> unit @@ portable

(** A full collection, which finds the promises that have been dropped, and
    wakes the domains that sleep in this module, so that they run the
    finalisers that it found for them to run. A domain that is blocked
    elsewhere, in a system call say, only runs its own once it polls again;
    [Lean_io] does not rely on that for the handles that are dropped, which it
    closes from any domain after a collection. *)
val collect : unit -> unit

(** [collect ()], unless a collection ended less than a hundredth of a second
    ago, or less than ten times as long as it took (or as the processor time
    that the program used meanwhile), or another domain has just claimed one:
    the collections that go through here, and those that waits for dropped
    promises make, take at most about a tenth of the time, and of one
    processor, for the whole program. [collect] itself is not limited.
    Returns whether it collected. *)
val collect_if_due : unit -> bool

type 'a promise

val new_promise : unit -> 'a promise

val resolve : 'a promise -> 'a -> unit @@ portable

(** The task of a promise, whose value is [None] if the promise is dropped
    before it is resolved. *)
val promise_result : 'a promise -> 'a option t @@ portable

(** The standard streams that the task being run has replaced, which go with
    the task from one domain to another. [Lean_io] makes and reads them; only
    one domain at a time uses them (see [lean_task.ml]). *)
type streams =
  { input : Lean_share.t option;
    output : Lean_share.t option;
    error : Lean_share.t option
  }

val streams : unit -> streams @@ portable

val set_streams : streams -> unit @@ portable
