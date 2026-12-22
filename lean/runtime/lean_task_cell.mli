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

@@ portable

(** The tasks of [Lean_task] and their states. A task is a [cell]. Its [state]
    is [Pending] until it becomes [Done] or [Failed], which happens once
    ([conclude]). A pending task is waiting for its turn or for the task that it
    depends on, is running, or is a promise not yet resolved. The state is read
    and replaced atomically.

    No function of this module starts or resumes a task. A function that changes
    a state returns the dependents that the change requires the scheduler to
    carry out. *)

(** A Lean value that a task carries, which may be passed to another domain.

    Lean code is not checked by OxCaml's type checker, so there is no static
    record of which values are safe to pass to another domain. A value can
    become reachable from another domain through the closure of a task, as the
    result of a task, as the value of a promise, or by being written to a
    reference or computed by a thunk that another domain can reach.

    Lean's runtime first visits everything reachable from such a value, and
    marks each object in its header ([lean_mark_mt]). The mark has two uses
    there. The reference count of a marked object is updated atomically, and a
    marked reference is read and written atomically.

    Neither use requires a mark here, so a value is not visited, and passing it
    to another domain costs nothing. There are no reference counts. The values
    that Lean code builds are immutable, including arrays (see
    [lean_vector.ml]). The objects of the runtime that can change are
    references, thunks and tasks, which always read and write their state
    atomically (see [Lean_ref], [Lean_thunk] and [Lean_task]), and handles and
    child processes, which have locks (see [Lean_handle] and [Lean_process]).
    Any Lean value may therefore be used by several domains at once. This fact,
    which the type checker does not know, is what makes the mode crossing sound.

    A visit would also be expensive here. Only the runtime's own objects have a
    field for a mark, so a visit could not stop at a constructor that an earlier
    visit had already reached. *)
type value : value mod portable contended

(** The value, as one that a task carries. *)
val carry : Lean_value.t -> value

(** The value that a task carries. *)
val carried : value -> Lean_value.t

(** A value of any type as a [Lean_value.t]. *)
val to_value : 'a -> Lean_value.t

(** The inverse of [to_value]. *)
val of_value : Lean_value.t -> 'a

(** The continuation of a waiting task. It is resumed only once, by the worker
    that takes it from a queue. The stack of a task can only reach what the task
    could reach while it ran, and the worker that the task leaves keeps no
    reference to it. These facts, which the type checker does not know, are what
    make the mode crossing sound. *)
type fiber : value mod portable contended

(** The fiber of a continuation. *)
val fiber : (unit, unit) Effect.Deep.continuation -> fiber

(** The continuation of a fiber. *)
val continuation : fiber -> (unit, unit) Effect.Deep.continuation

(** The standard streams that the running task has redirected (see [Lean_io]).
    They are used by one domain at a time, namely the domain that runs the task.
    That domain passes them to the synchronous tasks that it runs on its own
    stack, and takes them back afterwards. Without a pool, it does the same for
    every task that it runs. A new task of the pool starts without any
    ([Lean_task_context.slice], [Lean_task_context.without_streams]). Each
    stream is therefore a [value] that only one domain at a time can reach. *)
type streams =
  { input : value option;
    output : value option;
    error : value option
  }

(** The priority of a task, which decides where the task runs. It does not
    change. *)
type priority =
  | Queued of int
      (** The task waits in a queue of the pool. The priorities of the queues
          are 0 to [Lean_task_scheduler.max_priority], as in Lean. *)
  | Dedicated  (** The task has a domain of its own. *)
  | Synchronous
      (** The task runs in the domain where the task that it depends on
          finishes. *)

(** What a waiting task does when it runs. [f] is a Lean closure. With [io], [f]
    returns an [IO] action, and the job runs that action too. *)
type job =
  | Run of value  (** A closure to apply to [()]. *)
  | Map of
      { f : value;
        source : cell;
        io : bool
      }  (** [f] applied to the value of [source], which has finished. *)
  | Bind of
      { f : value;
        source : cell;
        io : bool
      }  (** As [Map], where [f] returns a task to wait for. *)
  | Forward of cell  (** The value of a task that has finished. *)

(** What a pending task is doing. A task goes from [Waiting] to [Running] when
    it is claimed ([claim]). It goes back to [Waiting] if its job returns a task
    for it to wait for ([forward]). *)
and stage =
  | Waiting of job
      (** Queued, or waiting for the task that it depends on to finish. *)
  | Running
  | Promised  (** Finished by resolving a promise. *)

(** The state of a task. [Done] contains the value of the task. [Done] and
    [Failed] are final: a task in one of them has finished, and its state does
    not change again. *)
and state =
  | Done of value
  | Failed of value  (** The exception that the task raised. *)
  | Pending of
      { stage : stage;
        dependents : dependent list
            (** What to start when this task finishes, the most recently added
                first, which is the order in which they are started, as in Lean.
                The synchronous ones run in that order, in the domain where this
                task finishes. The others are queued in that order, and run when
                the pool takes them from the queue. *)
      }

(** What to do when a task finishes. *)
and dependent =
  | Then of cell  (** Start this task. *)
  | Wake of waiter  (** Resume the waiting task, unless it has been resumed. *)
  | Forget of registration
      (** The task of a promise. Remove the task from its entry in the registry
          of promises, so that the registry does not keep its value alive. *)

(** Something for the pool to run. *)
and item =
  | Start of cell
  | Resume of suspended

(** A waiting task that is not on the stack of any worker. *)
and suspended = private
  { fiber : fiber;
    rank : int;
        (** The priority of the queue in which the task waits when it is
            resumed. *)
    current : cell option;
    streams : streams;
    held : int  (** Its [Lean_task_context.held] count. *)
  }

(** A task that waits for one of several tasks to finish. The waiter is
    registered with each of them. *)
and waiter =
  { mutable waiting : (suspended * cell list) option [@atomic]
        (** The task and the tasks that it waits for. The first of those to
            finish takes this value and resumes the task, so that the others,
            which may survive longer, no longer reference the task. *)
  }

(** The entry of a promise in the registry of the promises that may be dropped.
    It refers to the task of the promise until that task has finished. *)
and registration = { mutable pending : cell option [@atomic] }

(** A task. [state] and [canceled] are read and written atomically. [canceled]
    records that the task has been cancelled ([cancel], [conclude]). A cancelled
    task still runs, and its code can detect the cancellation with
    [IO.checkCanceled]. [priority] does not change. The type is private: a task
    is created with [create]. *)
and cell = private
  { mark : Lean_mark.t;
        (** The first field, where [Lean_block.classify] looks for the mark. *)
    mutable state : state; [@atomic]
    mutable canceled : bool; [@atomic]
    priority : priority
  }

(** Creates a [suspended] with the given fields. *)
val suspended :
  fiber:fiber ->
  rank:int ->
  current:cell option ->
  streams:streams ->
  held:int ->
  suspended

(** The number printed for the priority in a message: Lean's number for a
    priority of the pool, the next number for a dedicated task, and -1 for a
    synchronous one. *)
val priority_number : priority -> int

(** Creates a task in the given state, with no dependents. *)
val create : state -> priority:priority -> cell

(** Whether the task has finished, with a value or an exception. *)
val finished : cell -> bool

(** The value of a task that has finished. If the task failed, its exception is
    raised. *)
val result : cell -> Lean_value.t

(** Whether a job can be run now. *)
val ready : job -> bool

(** The result of a job, for the task that ran it. [Value] is the value of that
    task. [Task] is another task: the task that ran the job finishes in the same
    way as it ([forward]). *)
type outcome =
  | Value of Lean_value.t
  | Task of cell

(** Runs the job, which must be [ready]. *)
val perform_job : job -> outcome

(** The Lean function that created a task with this job, for messages. *)
val job_name : job -> string

(** The exception of the task whose value the job uses, if that task failed. The
    job then fails with the same exception, which has already been reported. *)
val source_failure : job -> value option

(** Claims the task if it can run and nothing else has started it. Returns its
    job, which the caller must then run. *)
val claim : cell -> job option

(** [add_dependent source dependent] records [dependent] to be carried out once
    [source] has finished. If [source] has already finished, [dependent] is
    returned for the caller to carry out. *)
val add_dependent : cell -> dependent -> dependent option

(** [unlink source waiter] removes [waiter] from the dependents of [source]. *)
val unlink : cell -> waiter -> unit

(** [forward cell next] makes [cell], which is running, finish in the same way
    as [next]. If [next] has already finished, the dependent that starts [cell]
    is returned for the caller to carry out. *)
val forward : cell -> cell -> dependent option

(** [conclude cell final] puts [cell] in its [final] state, unless it has
    already finished (as when a promise is resolved twice), and returns the
    dependents to carry out. If [cell] has been cancelled, the tasks that depend
    on it are cancelled first. *)
val conclude : cell -> state -> dependent list option

(** Marks the task as cancelled, unless it has finished. *)
val cancel : cell -> unit
