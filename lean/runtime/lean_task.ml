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

(** Lean's tasks, run by a pool of domains in the same way as the task manager
    of Lean's runtime runs them. The parts of the scheduler are in modules of
    their own:

    - [Lean_task_cell]: a task and its states;
    - [Lean_task_scheduler]: the queues of the pool and the counts of its
      domains;
    - [Lean_task_sleep]: how the domains sleep and are woken;
    - [Lean_task_context]: what the code running in each domain is doing;
    - [Lean_task_dropped]: finding the promises that the program has dropped;
    - [Lean_task_pool]: starting, running and finishing tasks.

    This module contains the waits and Lean's operations on tasks and promises.
    A domain that waits for a task ([Task.get]) runs the task if nothing has
    started it, unless the task is synchronous or is left to a dedicated domain
    ([may_run_here]). Otherwise, a waiting task that runs in a fiber is removed
    from its worker ([Pool.suspend]). A task that runs on the stack of its
    worker sleeps there instead ([sleeps]).

    The type checker checks these modules for data races, with two exceptions.
    The first is where a mode crossing is justified in a comment
    ([Lean_task_cell.fiber], and the functions on fibers in [Lean_task_pool]).
    The second is the Lean values that the tasks carry, which have type
    [Lean_task_cell.value]. The reasons why those may be passed to another
    domain are given there. *)

open Lean_task_cell
module Backoff = Lean_backoff
module Cell = Lean_task_cell
module Context = Lean_task_context
module Dropped = Lean_task_dropped
module Pool = Lean_task_pool
module Scheduler = Lean_task_scheduler
module Sleep = Lean_task_sleep

type streams = Lean_task_cell.streams =
  { input : value option;
    output : value option;
    error : value option
  }

type 'a t = cell

let max_priority = Scheduler.max_priority

let priority_of_nat (priority : Lean_nat.nat) =
  if
    Lean_nat.is_small priority
    && Lean_nat.small_nat_to_int priority <= max_priority
  then Int.max 0 (Lean_nat.small_nat_to_int priority)
  else max_priority + 1

let init = Pool.init

let streams = Context.streams

let set_streams = Context.set_streams

let pure (value : 'a) : 'a t =
  Cell.create (Done (carry (to_value value))) ~priority:(Queued 0)

let finished = Cell.finished

let value cell =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done value -> Some (carried value)
  | Failed _ | Pending _ -> None

let collect = Dropped.collect

let collect_if_due = Dropped.collect_if_due

(* Waiting for tasks *)

(** The condition that a domain sleeping inside a task waits for. Such a domain
    is not counted as running, so the pool may look quiet while one of them has
    been told that it can continue but has not yet woken up. The end of the
    program ([finalize]) waits for such domains. *)
type sleeper = { woken : unit -> bool @@ portable }

let sleepers : sleeper list Atomic.t = Atomic.make []

let rec change_sleepers f =
  let old = Atomic.get sleepers in
  if not (Atomic.compare_and_set sleepers old (f old)) then change_sleepers f

(** Runs [f ()] with the domain recorded in [sleepers] as sleeping until
    [woken ()]. *)
let asleep_until (woken : unit -> bool) f =
  let sleeper = { woken } in
  change_sleepers (fun all -> sleeper :: all);
  Lean_exn.protect
    ~finally:(fun () ->
      change_sleepers (List.filter (fun other -> other != sleeper)))
    f

(** Whether a domain sleeping inside a task is about to continue. *)
let sleeper_woken () =
  List.exists (fun sleeper -> sleeper.woken ()) (Atomic.get sleepers)

(** Sleeps until [woken ()], for at most [wait]. If the time runs out, which may
    be because a promise has been dropped in the meantime, collects unless
    another domain has just done so. Returns how long to sleep the next time. *)
let sleep_or_collect ~wait woken =
  let start = Backoff.now () in
  Sleep.sleep_until ~nanos:wait woken;
  if Backoff.now () - start >= wait
  then (
    ignore (Dropped.collect_for_promises () : bool);
    Backoff.next_wait wait)
  else wait

type extent = Cell.extent

let hold = Context.hold

let release = Context.release

let extent = Context.extent

let new_extent () = Cell.new_extent ~task:false

let of_task = Cell.extent_of_task

let ended = Cell.extent_ended

(** Calls [Pool.drain_dropped ()], unless the code running in this domain holds
    a reference or a thunk ([Context.held]), for which a callback could wait
    indefinitely. In that case an idle worker, a wait that holds nothing or the
    end of the program resolves the dropped promises instead. *)
let drain_if_free () = if Context.held () = 0 then Pool.drain_dropped ()

(** As [drain_if_free], for a domain that sleeps until its wait ends. If the
    code running in the domain holds a reference or a thunk, the dropped
    promises are left to a worker of the pool, which is created if every worker
    is occupied. Otherwise the wait would not end if it were for one of those
    promises and the pool had no worker to spare. *)
let drain_or_leave () =
  if Context.held () = 0
  then Pool.drain_dropped ()
  else if Dropped.has_dropped ()
  then Pool.leave_dropped_to_pool ()

(** Whether there are dropped promises for a wait in this domain to resolve. *)
let drainable () = Context.held () = 0 && Dropped.has_dropped ()

(** A worker sleeps inside a task until [finished ()]. Any task that it runs in
    the meantime leaves its stack when it finishes or waits, whichever happens
    first. *)
let rec worker_waits ~wait (finished : unit -> bool) =
  drain_or_leave ();
  if not (finished ())
  then
    match Pool.worker_blocks () with
    | Some item ->
      Pool.run_item item ~fiber:true;
      worker_waits ~wait finished
    | None ->
      let wait =
        sleep_or_collect ~wait (fun () ->
            finished () || Scheduler.needs_help (Pool.state ()) || drainable ())
      in
      Pool.worker_resumes ();
      worker_waits ~wait finished

(** A worker spins inside a task that it cannot leave, until [ready ()]. A task
    waits in this way for a reference or a thunk held by another task ([pause]),
    as it cannot be notified when the other task releases it. In the meantime
    the pool runs other tasks, possibly including the one that holds it, as in
    [worker_waits]. *)
let rec worker_spins ready =
  if not (ready ())
  then
    match Pool.worker_blocks () with
    | Some item ->
      Pool.run_item item ~fiber:true;
      worker_spins ready
    | None ->
      Backoff.spin_until (fun () ->
          ready () || Scheduler.needs_help (Pool.state ()));
      Pool.worker_resumes ();
      worker_spins ready

let pause spins ~ready =
  if spins < 1000
  then Domain.cpu_relax ()
  else if not (Pool.yield ())
  then
    if Context.in_pool ()
    then
      (* [ready] cannot be called from another domain, so the end of the program
         waits for this task to continue, as it does in Lean, whose workers also
         spin in this case. *)
      asleep_until (fun () -> true) (fun () -> worker_spins ready)
    else Backoff.spin_until ready

(** A domain outside the pool waits for [finished ()]. If the pool is quiet, a
    task can now only be finished by another domain outside the pool, or by the
    dropping of a promise, which a collection finds. If, in addition, the main
    domain is asleep or is the calling domain, a collection is run immediately,
    if one is due ([collect_for_promises]). Otherwise collections are run from
    time to time, as in [worker_waits]. *)
let rec outside_waits ~wait finished =
  drain_or_leave ();
  if not (finished ())
  then (
    let epoch = Atomic.get Pool.quiet_epoch in
    if
      Scheduler.quiet (Pool.state ())
      && (Atomic.get Pool.main_asleep || Domain.is_main_domain ())
      && Dropped.collect_for_promises ()
    then drain_or_leave ();
    if not (finished ())
    then
      let wait =
        sleep_or_collect ~wait (fun () ->
            finished ()
            || (not (Int.equal (Atomic.get Pool.quiet_epoch) epoch))
            || drainable ())
      in
      outside_waits ~wait finished)

(** The domain sleeps until [finished ()]. A task with a dedicated domain does
    not count as running while it sleeps, so the pool may be quiet then, as it
    may be while the workers sleep. A domain outside the pool may already be
    asleep here, when the waiting code is a callback on a dropped promise that
    the domain resolved during a wait. The domain is counted as asleep once, for
    the outermost wait. *)
let sleeps finished =
  asleep_until finished @@ fun () ->
  if Context.in_pool ()
  then worker_waits ~wait:Backoff.first_wait finished
  else if Context.fall_asleep ()
  then outside_waits ~wait:Backoff.first_wait finished
  else
    let dedicated = Context.dedicated () in
    let main = Domain.is_main_domain () in
    Atomic.incr Pool.outside_waiting;
    if dedicated then Pool.count_dedicated (-1);
    if main then Atomic.set Pool.main_asleep true;
    if dedicated || main then Pool.settled ();
    outside_waits ~wait:Backoff.first_wait finished;
    if main then Atomic.set Pool.main_asleep false;
    if dedicated then Pool.count_dedicated 1;
    Atomic.decr Pool.outside_waiting;
    Context.wake_up ()

(** Waits until one of [cells] has finished. Without a pool, only the dropping
    of a promise can make one finish. A task in a fiber is suspended, unless the
    waiting code was called from C, which no effect can cross. In that case the
    domain sleeps, as it does for a task that runs on its stack. *)
let rec wait_for (cells : cell list) =
  let finished () = List.exists finished cells in
  drain_if_free ();
  if not (finished ())
  then
    if Pool.serial ()
    then (
      collect ();
      drain_if_free ();
      if not (finished ())
      then
        Lean_exit.internal_panic
          "waiting for a task that can never finish: there is no pool of \
           workers to run it (the task manager has not been started, \
           LEAN_NUM_THREADS is 0, or domains cannot be created), and no \
           promise that it waits for has been dropped")
    else if Context.in_fiber () && Pool.suspend cells
    then wait_for cells
    else sleeps finished

(** Whether the task being run is synchronous. *)
let in_synchronous_task () =
  match Context.current () with
  | Some { priority = Synchronous; _ } -> true
  | Some { priority = Queued _ | Dedicated; _ } | None -> false

(** Whether [cell], which is ready to run, may be run by a domain that waits for
    it. A synchronous task is left to the code that finishes the task that it
    depends on, which starts such tasks in turn, as Lean does. A waiting task
    runs it only if the waiting task is itself synchronous. The waiting task may
    then be running in that same turn, in which case Lean panics. A dedicated
    task is left to its domain. Run by a waiting task of the pool, it would
    occupy a worker for as long as it ran. A domain outside the pool runs a
    dedicated task that is delayed, since the dedicated domains may all be
    waiting for delayed tasks, in which case none of them would ever take it.
    The domain takes the task from the delayed tasks ([Pool.take_delayed]), so
    the caller must run it when the result is [true]. *)
let may_run_here (cell : cell) =
  match cell.priority with
  | Synchronous -> in_synchronous_task ()
  | Dedicated -> (not (Context.in_pool ())) && Pool.take_delayed cell
  | Queued _ -> true

(** Waits for [cell] to finish, running it in the calling domain if nothing has
    started it. *)
let rec wait cell =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done _ | Failed _ -> ()
  | Pending { stage = Waiting job; _ } when Cell.ready job && may_run_here cell
    ->
    Pool.run cell;
    wait cell
  | Pending { stage = Waiting _ | Running | Promised; _ } -> wait_for [cell]

let get (cell : 'a t) : 'a =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done value -> of_value (carried value)
  | Failed _ | Pending _ ->
    wait cell;
    of_value (result cell)

let spawn_job job ~priority : cell =
  let cell =
    Cell.create (Pending { stage = Waiting job; dependents = [] }) ~priority
  in
  Pool.start (Start cell);
  cell

let failed_here exn : cell =
  Cell.create (Failed (carry (to_value exn))) ~priority:(Queued 0)

(** Runs [f ()] immediately in the calling domain and returns its task. As for a
    task of the pool, an exception is reported and kept for any caller that gets
    the value, and the task has an extent of its own ([Pool.in_extent]). *)
let run_now ~what ~priority (f : unit -> cell) : cell =
  match Pool.in_extent f with
  | cell -> cell
  | exception exn ->
    Pool.report_failure exn ~what ~priority;
    failed_here exn

(** Interprets a priority given by a client in the same way as
    [priority_of_nat]. A priority that is too high gets a dedicated domain. A
    negative priority, which Lean's [Task.Priority] cannot be, gets the lowest
    priority of the queues. *)
let checked priority =
  if priority > max_priority then Dedicated else Queued (Int.max 0 priority)

let spawn (f : unit -> 'a) ~priority : 'a t =
  let priority = checked priority in
  if Pool.serial ()
  then run_now ~what:"Task.spawn" ~priority (fun () -> pure (f ()))
  else spawn_job (Run (carry (to_value f))) ~priority

(** Creates a task for [job], which uses the value of [source]. With [sync], the
    task runs where [source] finishes. *)
let after (source : cell) job ~priority ~sync : cell =
  let priority = if sync then Synchronous else checked priority in
  let cell =
    Cell.create (Pending { stage = Waiting job; dependents = [] }) ~priority
  in
  Pool.add_dependent source (Then cell);
  cell

let immediate source ~sync = (sync || Pool.serial ()) && finished source

let map_job f source ~io ~priority ~sync =
  after source (Map { f = carry f; source; io }) ~priority ~sync

let bind_job f source ~io ~priority ~sync =
  after source (Bind { f = carry f; source; io }) ~priority ~sync

(** Applies [f] immediately, in the calling domain, to the value of [source],
    which has finished, and returns the resulting task. If [source] failed, its
    exception has already been reported. *)
let now_after ~what ~priority ~sync (source : 'a t) (f : 'a -> cell) : cell =
  let priority = if sync then Synchronous else checked priority in
  match get source with
  | exception exn -> failed_here exn
  | value -> run_now ~what ~priority (fun () -> f value)

let map (f : 'a -> 'b) (source : 'a t) ~priority ~sync : 'b t =
  if immediate source ~sync
  then
    now_after ~what:"Task.map" ~priority ~sync source (fun value ->
        pure (f value))
  else map_job (to_value f) source ~io:false ~priority ~sync

let bind (source : 'a t) (f : 'a -> 'b t) ~priority ~sync : 'b t =
  if immediate source ~sync
  then now_after ~what:"Task.bind" ~priority ~sync source f
  else bind_job (to_value f) source ~io:false ~priority ~sync

let map_io (f : 'a -> unit -> 'b) (source : 'a t) ~priority ~sync : 'b t =
  if immediate source ~sync
  then
    now_after ~what:"IO.mapTask" ~priority ~sync source (fun value ->
        pure (f value ()))
  else map_job (to_value f) source ~io:true ~priority ~sync

let bind_io (source : 'a t) (f : 'a -> unit -> 'b t) ~priority ~sync : 'b t =
  if immediate source ~sync
  then
    now_after ~what:"IO.bindTask" ~priority ~sync source (fun value ->
        f value ())
  else bind_job (to_value f) source ~io:true ~priority ~sync

let wait_any (tasks : 'a t list) : 'a =
  let first () = List.find_opt finished tasks in
  if Option.is_none (first ()) && not (List.is_empty tasks) then wait_for tasks;
  match first () with
  | Some cell -> of_value (result cell)
  | None ->
    Lean_exit.internal_panic
      "IO.waitAny: expected a nonempty list of tasks, got []"

let cancel = Cell.cancel

let check_canceled () =
  match Context.current () with
  | None -> false
  | Some cell ->
    Atomic.Loc.get [%atomic.loc cell.canceled]
    || Scheduler.shutting_down (Pool.state ())

(* No dropped promise is resolved here, as Lean code may hold a lock of the
   runtime (see [finalize]). *)
let state (cell : 'a t) =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Pending { stage = Waiting _; _ } -> 0
  | Pending { stage = Running | Promised; _ } -> 1
  | Done _ | Failed _ -> 2

(* Promises. Lean resolves a dropped promise to [none] when its reference count
   reaches zero. Here this happens later, after a collection has found the
   promise unreachable. That collection may be one that the program runs anyway,
   one run by a domain that has waited for a task for some time
   ([sleep_or_collect], or an idle worker of the pool), or one run at the end of
   the program ([finalize]). *)

type 'a promise = { task : cell }

(* The promise is kept alive until it has been resolved. Apart from this, the
   caller only needs the task of the promise, which does not prevent the promise
   from being collected, and so treated as dropped, before this point. *)
let resolve_option (promise : 'a promise) (value : 'a option) =
  Pool.finish promise.task (Done (carry (to_value value)));
  ignore (Sys.opaque_identity promise : 'a promise)

(* The finaliser does not receive the promise, so that the weak pointer in
   [promises] is emptied by the collection that finds the promise unreachable.
   Like [promises], the finaliser only reaches the task through the
   registration, which releases the task when the promise is resolved. The
   contents of a resolved promise can therefore be collected as soon as the
   promise is. *)
let new_promise () : 'a promise =
  let task =
    Cell.create
      (Pending { stage = Promised; dependents = [] })
      ~priority:(Queued 0)
  in
  (* Not plain [Some task]: the promise is a block of the same shape, which the
     compiler might then share with this one, so that the registration would
     keep the promise alive. *)
  let registration = { pending = Some (Sys.opaque_identity task) } in
  Atomic.incr Dropped.unresolved;
  Pool.add_dependent task (Forget registration);
  let promise = { task } in
  Gc.finalise_last
    (fun () ->
      match Atomic.Loc.get [%atomic.loc registration.pending] with
      | Some task -> Dropped.drop task
      | None -> ())
    promise;
  Dropped.register (Obj.repr promise) registration;
  promise

let resolve (promise : 'a promise) (value : 'a) =
  resolve_option promise (Some value)

(* Not inlined, so that the caller keeps the promise alive until this point. If
   it were inlined, the field could be read earlier, and the promise treated as
   dropped while the program still uses it. *)
let[@inline never] promise_result (promise : 'a promise) : 'a option t =
  promise.task

(* The end of the program. Lean's [lean_finalize_task_manager] lets the workers
   finish all queued and running tasks, including those that nothing waits for,
   while [IO.checkCanceled] returns true. A worker that is sleeping until
   something that can no longer happen is abandoned (Lean would not exit). As in
   Lean, [IO.Process.exit] and an internal panic do not wait (see
   [Lean_exit.wait_for_tasks_at_exit]).

   Lean also resolves a promise to [none] as soon as it is dropped, even if no
   task was ever started. This may allow tasks to continue, or run callbacks in
   the domain where the promise is dropped. Here dropped promises are found by a
   collection, and the end of the program is organised around this. [finalize]
   first collects and resolves the dropped promises found, and only then runs
   the queued tasks in this domain. Those tasks may block this domain, as a task
   that reads its input does. Work in progress means a queued task, a worker
   running a task, a running task with a dedicated domain, a domain that sleeps
   inside a task and has been told to continue, or a domain resolving dropped
   promises ([Dropped.draining]), including the callbacks that it runs.

   While there is work in progress, [finalize] waits. Like a waiting task, it
   collects after a hundredth of a second, then after twice as long each time,
   up to a second, because a task may be unable to finish until a promise has
   been dropped. Once there is no work in progress, [finalize] collects,
   resolves the dropped promises found, and waits again for any work that this
   has allowed to continue. It only collects while some promise is unresolved,
   since otherwise there are none to find. The program ends when no dropped
   promise has been resolved, by any domain, since the count was read before the
   first of these waits. None of this is done when the program does not wait for
   its tasks, or when another domain is ending the process
   ([Lean_exit.wait_for_tasks_at_exit]).

   Dropped promises are resolved, and so the callbacks on them run, in only
   three places. The first is a domain that waits for a task ([wait_for],
   [worker_waits], [outside_waits]) while the code running there holds no
   reference or thunk ([Context.held], [drain_if_free]). The second is an idle
   worker of the pool, which a wait that holds something asks for
   ([drain_or_leave]). The third is [finalize] itself. They are never resolved
   where Lean code may hold a lock of the runtime (on a reference being
   modified, a thunk being forced or a handle that it has locked), such as in
   [state] or the sleeps of [Lean_io], because a callback could then wait for
   that lock indefinitely. A collection run anywhere else only finds them. *)

let finalize () =
  let s = Pool.state () in
  let has_work =
    Scheduler.workers s > 0
    || Scheduler.dedicated_running s > 0
    || Scheduler.queued s > 0
    || (not (List.is_empty (Atomic.get sleepers)))
    || Atomic.get Dropped.unresolved > 0
  in
  let in_task = Option.is_some (Context.current ()) in
  if has_work && (not in_task) && Lean_exit.wait_for_tasks_at_exit ()
  then (
    Pool.shut_down ();
    if Domain.is_main_domain ()
    then (
      Atomic.set Pool.main_asleep true;
      Atomic.incr Pool.quiet_epoch;
      Sleep.wake_waiters ());
    (* The queued tasks may block this domain, which would then never collect,
       so the dropped promises are found and resolved first. *)
    let collect_promises () =
      if Atomic.get Dropped.unresolved > 0
      then (
        collect ();
        Pool.drain_dropped ())
    in
    collect_promises ();
    Pool.run_queued ();
    Dropped.restart_waits ();
    let quiet_now () =
      Scheduler.quiet (Pool.state ())
      && (not (sleeper_woken ()))
      && Atomic.get Dropped.draining = 0
    in
    let rec wait_until_quiet ~wait =
      if not (quiet_now ())
      then (
        let wait = sleep_or_collect ~wait quiet_now in
        Pool.drain_dropped ();
        wait_until_quiet ~wait)
    in
    let rec settle resolved =
      wait_until_quiet ~wait:Backoff.first_wait;
      collect_promises ();
      wait_until_quiet ~wait:Backoff.first_wait;
      let now_resolved = Atomic.get Dropped.dropped_resolved in
      if now_resolved <> resolved then settle now_resolved
    in
    settle (Atomic.get Dropped.dropped_resolved))

let () = Domain.Safe.at_exit finalize
