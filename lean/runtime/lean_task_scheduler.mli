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

(** The state of the scheduler of [Lean_task]: the queues of the pool and the
    counts of its domains. The state is immutable. Each function below that
    changes it returns the new state, together with the decision that the caller
    must act on, if there is one. The scheduler applies these functions
    atomically. ['a] is the type of the items that the pool runs. *)

(** A queue of items. *)
type 'a queue = private
  { front : 'a list;  (** The items that leave first, in that order. *)
    back : 'a list  (** The other items, the most recently added first. *)
  }

(** The state of the scheduler. *)
type 'a t = private
  { queues : 'a queue list;  (** By priority, the highest first. *)
    queued : int;
    workers : int;  (** The domains of the pool. *)
    idle : int;  (** Those not running a task. *)
    blocked : int;
        (** Workers asleep inside a task that could not be suspended. *)
    dedicated_domains : int;  (** The domains created for dedicated tasks. *)
    dedicated_running : int;  (** Those whose task is not asleep in a wait. *)
    delayed : 'a queue;
        (** Dedicated tasks that the first of those domains to finish its task
            will run. *)
    worker_limit : int;
        (** The pool creates no more domains than this. The limit is lowered
            when a domain cannot be created, and restored later
            ([allow_spawns]). *)
    shutting_down : bool
  }

(** The highest priority that selects a queue of the pool. The priorities of the
    queues are 0 to [max_priority], as in Lean. *)
val max_priority : int

(** The number of workers that may run tasks at once. This is [LEAN_NUM_THREADS]
    if it is set, and otherwise one fewer than the number of processors, which
    leaves one for the main domain.

    Lean reads [LEAN_NUM_THREADS] with C's [atoi] and converts the result to an
    unsigned 32-bit number. White space and a sign may precede the digits. The
    digits end at the first other character, and the number is 0 if there are
    none. A number outside the range of C's [long] is replaced by the nearest
    number in that range. A negative number is therefore usually read as a very
    large number of workers. *)
val max_workers : int

(** The number of domains that the program may have, including the main domain.
    OxCaml allows 128 by default. *)
val max_domains : int

(** The pool never has more workers than this. With the default number of
    domains, this leaves some for tasks with dedicated domains. *)
val hard_worker_limit : int

(** The number of dedicated tasks that may have domains at the same time. The
    other domains are left for the pool: [max_workers] of them, or eight if
    [max_workers] is larger. Dedicated tasks therefore cannot take every domain.
    One dedicated task may have a domain whenever that leaves a domain for the
    pool. *)
val dedicated_limit : int

(** The state of a scheduler with no domain and nothing to run. *)
val create : unit -> 'a t

(** The number of workers running a task. *)
val running : 'a t -> int

(** Whether as many workers are running tasks as may do so at once. [resolving]
    is the number of workers that are resolving dropped promises, which are not
    counted against [max_workers]. *)
val at_capacity : 'a t -> resolving:int -> bool

(** Whether nothing that could finish a task is running or about to run.
    Sleeping tasks with dedicated domains are not counted. *)
val quiet : 'a t -> bool

(** Whether the domains counted in the state, together with the main domain, are
    no more than [max_domains]. If a domain cannot be created although there is
    room, either a dedicated domain that is no longer counted has yet to end, or
    a host program has domains of its own. *)
val has_room : 'a t -> bool

(** Whether something is queued that only a worker sleeping inside a task can
    run, because no more domains can be created and every worker is asleep. *)
val needs_help : 'a t -> bool

(** What the caller of [enqueue] does next. *)
type enqueue_action =
  | Run_in_caller
      (** The item was not queued, because the pool has no worker and cannot
          create one. The caller runs it. *)
  | Wake_worker
  | Spawn_worker  (** The state already counts the new worker, as idle. *)
  | Ask_for_help
      (** Wake the domains that sleep inside tasks, one of which runs the item
          ([needs_help]). *)
  | No_action  (** The item stays queued until a worker is free. *)

(** Queues the item with the given priority. If [first], the item is put before
    the items already queued with the same priority. A priority above
    [max_priority] selects the queue of [max_priority]. [resolving] is as for
    [at_capacity]. *)
val enqueue :
  'a t ->
  'a ->
  priority:int ->
  first:bool ->
  resolving:int ->
  'a t * enqueue_action

(** Decides how the pool gets a worker for [pending] pieces of work, as
    [enqueue] does for the queued items. The result is never [Run_in_caller].
    The caller counts as pending the queued items and anything else that a
    worker must do. [resolving] is as for [at_capacity]. *)
val call_worker :
  'a t -> pending:int -> resolving:int -> 'a t * enqueue_action

(** Decides how the pool gets a worker to resolve dropped promises. The result
    is [Wake_worker] if a worker is idle. Otherwise it is [Spawn_worker], unless
    the pool has as many workers as it may have, in which case it is
    [No_action]. Unlike [call_worker], the decision does not depend on the
    number of workers that are running tasks. A worker that resolves dropped
    promises is not counted against [max_workers], and more than [max_workers]
    workers may be running tasks once a worker that slept inside a task has
    continued. *)
val call_resolver : 'a t -> 'a t * enqueue_action

(** The state once the worker announced by [Spawn_worker] or
    [Spawn_extra_worker] could not be created, and the number of workers left.
    The pool is limited to those workers until [allow_spawns]. *)
val worker_not_spawned : 'a t -> 'a t * int

(** Restores the limit on the number of workers to [hard_worker_limit]. *)
val allow_spawns : 'a t -> 'a t

(** Takes the first item of the highest priority for an idle worker, which then
    counts as running. Returns no item if nothing is queued, or if as many
    workers are running tasks as may do so at once ([at_capacity]). *)
val take : 'a t -> resolving:int -> 'a t * 'a option

(** Takes the first item of the highest priority for a domain that is not
    counted as an idle worker. *)
val take_queued : 'a t -> 'a t * 'a option

(** An idle worker no longer counts as idle. *)
val worker_busy : 'a t -> 'a t

(** A worker counts as idle again. *)
val worker_idle : 'a t -> 'a t

(** What a worker does that is about to sleep inside a task. *)
type 'a block_action =
  | Run_instead of 'a
      (** No more domains can be created and every worker is asleep. The worker
          runs the item in a fiber and does not sleep. It is not counted as
          blocked. *)
  | Wake_idle_worker
  | Spawn_extra_worker  (** The state already counts the new worker, as idle. *)
  | Sleep

(** Counts a worker as blocked, unless the result is [Run_instead]. *)
val block : 'a t -> 'a t * 'a block_action

(** A blocked worker no longer counts as blocked. *)
val unblock : 'a t -> 'a t

(** What the scheduler does with a dedicated task. *)
type dedicated_action =
  | Spawn_domain  (** The state already counts the new domain, as running. *)
  | Delay
      (** As many dedicated tasks as are allowed have a domain. The item is in
          [delayed]. *)
  | Queue_in_pool
      (** No dedicated domain can exist. The caller queues the item in the pool.
      *)

(** Decides how a dedicated task, given as the item that starts it, gets to run.
    A dedicated task never occupies a worker, unless there can be no dedicated
    domain at all. *)
val start_dedicated : 'a t -> 'a -> 'a t * dedicated_action

(** The state once the domain announced by [Spawn_domain] for the item could not
    be created. The item is delayed. If no dedicated domain is left to run the
    delayed items, they are removed from the state and returned, the oldest
    first, for the caller to queue in the pool. *)
val dedicated_not_spawned : 'a t -> 'a -> 'a t * 'a list

(** Takes the oldest delayed item for a dedicated domain that has finished its
    task. If there is none, the domain ends and is no longer counted. *)
val next_delayed : 'a t -> 'a t * 'a option

(** Removes the delayed items that satisfy the predicate, for a domain that runs
    such an item itself. The other items keep their order. Returns whether an
    item was removed. An item left in the state would keep its task, and the
    result of the task, alive until a dedicated domain took it. *)
val take_delayed : 'a t -> ('a -> bool) -> 'a t * bool

(** Adds the given number, 1 or -1, to the count of dedicated domains whose task
    is not asleep in a wait. *)
val count_dedicated : 'a t -> int -> 'a t

(** [check_canceled] returns [true] in every task from this point. *)
val shut_down : 'a t -> 'a t
