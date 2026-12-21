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

open Lean_task_cell
module Backoff = Lean_backoff
module Cell = Lean_task_cell
module Context = Lean_task_context
module Dropped = Lean_task_dropped
module Scheduler = Lean_task_scheduler
module Sleep = Lean_task_sleep

(* A new domain starts with the minor heap size that the program was started
   with, regardless of any later change to that of the first domain. A domain
   that runs tasks enlarges its minor heap to the size that the domain which
   started the task manager had at that time, if that is larger. It never
   shrinks it. Small minor heaps make every domain stop for collections far more
   often. *)
let minor_heap_words = Atomic.make 0

let record_minor_heap () =
  Atomic.set minor_heap_words (Gc.get ()).minor_heap_size

let adopt_minor_heap () =
  let words = Atomic.get minor_heap_words in
  let params = Gc.get () in
  if words > params.minor_heap_size
  then Gc.set { params with minor_heap_size = words }

let scheduler : item Scheduler.t Atomic.t = Atomic.make (Scheduler.create ())

let state () = Atomic.get scheduler

(** Replaces the state [s] of the scheduler by [fst (f s)], atomically, and
    returns [snd (f s)]. *)
let rec update f =
  let old = Atomic.get scheduler in
  let next, result = f old in
  if Atomic.compare_and_set scheduler old next then result else update f

(** As [update], for a change of state with no result. *)
let change f = update (fun s -> f s, ())

(** Whether the program has asked for tasks to run in parallel. Lean programs
    call [lean_init_task_manager] once their modules have been initialised.
    Until then, in Lean as here, a task runs where it is created. *)
let started = Atomic.make false

(** Whether the tasks of the pool run in fibers. *)
let fibers = Atomic.make false

(* The size of the stack of a fiber is fixed when the program starts, by the
   runtime parameter [Xfiber_stack_size]. Lean code recurses deeply, so the
   tasks of the pool only run in fibers if that gives them as much stack as a
   domain has ([Xmain_stack_size]). Otherwise a task runs on the stack of its
   worker, which sleeps when the task waits. As in Lean, the pool may run an
   additional worker while that worker sleeps. Only once no more domains can be
   created do tasks run in fibers, on the sleeping workers. *)
let init () =
  record_minor_heap ();
  let limit = (Gc.get ()).stack_limit in
  let size parameter = min limit (Gc.Tweak.get parameter) in
  Atomic.set fibers (size "fiber_stack_size" >= size "main_stack_size");
  Atomic.set started true

let serial () =
  (not (Atomic.get started))
  || Scheduler.max_workers = 0 || Scheduler.max_domains = 1

let shut_down () = change Scheduler.shut_down

let count_dedicated count = change (fun s -> Scheduler.count_dedicated s count)

let take_delayed (cell : cell) =
  update (fun s ->
      Scheduler.take_delayed s (function
        | Start other -> other == cell
        | Resume _ -> false))

(* Fibers. The standard library does not state that the three functions below
   may be used from any domain. Each of them may, for the reason given with
   it. *)

type _ Effect.t +=
  | Suspend : cell list -> unit Effect.t
        (** Performed by a task to wait until one of the tasks has finished. *)
  | Yield : unit Effect.t
        (** Performed by a task that is waiting for another task to finish an
            operation, and cannot be notified when it has. The other task may be
            waiting for its turn in the pool. *)

(* [Effect.Deep.match_with] runs the function in a new fiber on the stack of the
   calling domain, and touches no other state. *)
let start_fiber :
    ((unit -> unit) -> unit -> (unit, unit) Effect.Deep.handler -> unit)
    @ portable =
  Obj.magic_portable Effect.Deep.match_with

(* [Effect.Deep.continue] attaches the stack of the continuation to that of the
   calling domain. No other domain can reach that stack: a continuation is
   resumed only once, by the worker that takes it from a queue
   ([Lean_task_cell.fiber]). *)
let continue :
    ((unit, unit) Effect.Deep.continuation -> unit -> unit) @ portable =
  Obj.magic_portable Effect.Deep.continue

(* [Effect.perform] searches only the stack of the calling domain for a
   handler. *)
let perform : (unit Effect.t -> unit) @ portable =
  Obj.magic_portable (Effect.perform [@alert "-unsafe_effects"])

let suspend cells =
  match perform (Suspend cells) with
  | () -> true
  | exception Effect.Unhandled (Suspend _) -> false

let yield () =
  match perform Yield with
  | () -> true
  | exception Effect.Unhandled Yield -> false

let report_failure exn ~what ~priority =
  match exn with
  | Out_of_memory -> Lean_exit.internal_panic "out of memory"
  | _ ->
    let backtrace =
      match Printexc.get_backtrace () with
      | "" -> ""
      | backtrace -> "\n" ^ backtrace
    in
    Lean_exit.best_effort (fun () ->
        Lean_exit.prerr_line
          (Printf.sprintf "Lean runtime: a task (%s, priority %d) raised %s%s"
             what
             (Cell.priority_number priority)
             (Printexc.to_string exn) backtrace))

(* A task may leave its body while it holds something. An OxCaml exception,
   raised by an OxCaml function that Lean code called, may have left a [modify]
   between its [take] and its [put]. The function runs on the stack of this
   domain, where the count would otherwise stay raised for the code that
   continues here. A task in a fiber may end in another domain than the one in
   which it started: [Context.slice] then restores the state of that domain. *)
let in_extent f =
  let held = Context.held () in
  let outer = Context.enter_extent () in
  Lean_exn.protect f ~finally:(fun () ->
      Context.leave_extent outer;
      Context.set_held held)

(** How many tasks are suspended in a wait, and so are not on any domain. *)
let suspended_tasks = Atomic.make 0

let outside_waiting = Atomic.make 0

let quiet_epoch = Atomic.make 0

let main_asleep = Atomic.make false

let settled () =
  let s = Atomic.get scheduler in
  let outside = Atomic.get outside_waiting > 0 in
  if Scheduler.quiet s && outside then Atomic.incr quiet_epoch;
  if Scheduler.shutting_down s || (Scheduler.quiet s && outside)
  then Sleep.wake_waiters ()

(** As [Context.without_streams], for starting [cell] on the stack of this
    domain. As in Lean, a synchronous task runs with the streams of the code
    that finishes the task that it depends on. Without a pool, a task runs with
    the streams of the code that starts it. *)
let starting (cell : cell) f =
  match cell.priority with
  | Synchronous -> f ()
  | Queued _ | Dedicated ->
    if serial () then f () else Context.without_streams f

(** The priority of the queue in which a task waits. A dedicated task is only
    queued when it can have no domain of its own, and then goes before the
    others. A synchronous task is never queued. *)
let queue_priority = function
  | Queued priority -> priority
  | Dedicated -> Scheduler.max_priority
  | Synchronous -> Lean_exit.internal_panic "a synchronous task was queued"

(** Whether [exn], raised by [Domain.spawn], means that every domain that the
    program may have is in use ([caml_domain_spawn]). *)
let no_free_domain = function
  | Failure message -> String.equal message "failed to allocate domain"
  | _ -> false

(** Called when [Domain.spawn] raises [exn]. If the system could not create a
    thread, or memory ran out, the program ends, as in Lean. Otherwise the
    caller continues without the domain. Nothing is printed if the exception
    means that no more domains can be created ([caml_domain_spawn]). Any other
    exception is reported on standard error, once. A hook installed by the host
    with [Domain.before_first_spawn] may have raised it. *)
let spawn_failed =
  let reported = Atomic.make false in
  fun exn ->
    let message =
      match exn with
      | Failure message | Sys_error message -> message
      | exn -> Printexc.to_string exn
    in
    let report what =
      Lean_exit.best_effort (fun () ->
          Lean_exit.prerr_line ("Lean runtime: " ^ what ^ ": " ^ message))
    in
    match exn with
    | Out_of_memory -> Lean_exit.internal_panic "out of memory"
    | Sys_error _ when String.starts_with ~prefix:"failed to create" message ->
      report "could not create a thread for tasks";
      Lean_exit.abort ()
    | _ ->
      let capacity =
        no_free_domain exn
        || String.equal message "domain creation not allowed during shutdown"
      in
      if (not capacity) && not (Atomic.exchange reported true)
      then report "could not create a domain for tasks"

(** When the pool last failed to create a domain, on the clock of [Backoff.now].
*)
let last_failed_spawn = Atomic.make 0

(** Restores the limit on the number of workers, which a failure to create a
    domain lowers, once a hundredth of a second has passed since the failure.
    The pool then tries again to create a domain when it needs one. A domain
    becomes available when a dedicated task finishes, for example. *)
let allow_spawns () =
  if
    Scheduler.worker_limit (Atomic.get scheduler) < Scheduler.hard_worker_limit
    && Backoff.now () - Atomic.get last_failed_spawn >= Backoff.first_wait
  then change Scheduler.allow_spawns

(** When a dedicated domain last finished a task, on the clock of [Backoff.now].
*)
let last_dedicated_finish = Atomic.make (-Backoff.longest_wait)

(** Creates a domain that runs [body], for dedicated tasks. A dedicated domain
    that has finished its tasks is no longer counted by the scheduler, but is
    one of the domains of the program until it has ended. If every domain is in
    use although the scheduler has room for this one ([Scheduler.has_room]), and
    a dedicated domain finished a task during the last second, the creation is
    therefore tried again. *)
let rec spawn_dedicated (body : unit -> unit) =
  match
    (Domain.Safe.spawn [@alert "-use_multicore"]) (fun () ->
        Lean_exn.with_async_exns body)
  with
  | (_ : unit Domain.t) -> ()
  | exception exn
    when no_free_domain exn
         && Scheduler.has_room (Atomic.get scheduler)
         && Backoff.now () - Atomic.get last_dedicated_finish
            < Backoff.longest_wait ->
    Backoff.pause ();
    spawn_dedicated body

(* The functions below are mutually recursive for two reasons. Finishing a task
   starts the tasks that depend on it ([finish], [notify], [start]), and a
   synchronous one runs immediately ([run]), which finishes it in turn. Queueing
   an item may create a worker ([enqueue], [spawn_worker]), whose body runs
   items ([work], [run_item]). *)

let rec start item =
  match item with
  | Start cell -> (
    match cell.priority with
    | Synchronous -> run cell
    | (Queued _ | Dedicated) when serial () -> run cell
    | Dedicated -> start_dedicated cell
    | Queued _ -> enqueue item ~first:false)
  | Resume _ -> enqueue item ~first:true

(** Resumes the task of [waiter] if it is still waiting. *)
and wake waiter =
  match Atomic.Loc.exchange [%atomic.loc waiter.waiting] None with
  | None -> ()
  | Some (suspended, sources) ->
    Atomic.decr suspended_tasks;
    List.iter (fun source -> Cell.unlink source waiter) sources;
    start (Resume suspended)

and notify = function
  | Then cell -> start (Start cell)
  | Wake waiter -> wake waiter
  | Forget registration -> (
    match Atomic.Loc.exchange [%atomic.loc registration.pending] None with
    | Some _ -> Atomic.decr Dropped.unresolved
    | None -> ())

and enqueue item ~first =
  allow_spawns ();
  let priority =
    match item with
    | Start cell -> queue_priority cell.priority
    | Resume suspended -> suspended.rank
  in
  let action =
    update (fun s ->
        Scheduler.enqueue s item ~priority ~first
          ~resolving:(Atomic.get Dropped.resolving))
  in
  match action with
  | Run_in_caller -> run_item item ~fiber:false
  | Wake_worker -> Sleep.wake_worker ()
  | Spawn_worker -> spawn_worker ()
  | Ask_for_help -> Sleep.wake_waiters ()
  | No_action -> ()

(** Carries out a decision of [Scheduler.call_worker]. *)
and call_worker (action : Scheduler.enqueue_action) =
  match action with
  | Wake_worker -> Sleep.wake_worker ()
  | Spawn_worker -> spawn_worker ()
  | Ask_for_help -> Sleep.wake_waiters ()
  | Run_in_caller | No_action -> ()

and leave_dropped_to_pool () =
  allow_spawns ();
  call_worker (update Scheduler.call_resolver)

and spawn_worker () =
  match
    (Domain.Safe.spawn [@alert "-use_multicore"]) (fun () ->
        Lean_exn.with_async_exns worker)
  with
  | (_ : unit Domain.t) -> ()
  | exception ((Failure _ | Sys_error _ | Out_of_memory) as exn) ->
    spawn_failed exn;
    (* No domain can be created at present, so the pool is limited to the
       workers that it has until [allow_spawns] lets it try again. If the pool
       has no domain at all, the queued items are run in the calling domain. *)
    Atomic.set last_failed_spawn (Backoff.now ());
    let workers = update Scheduler.worker_not_spawned in
    if workers = 0 then run_queued () else Sleep.wake_waiters ()

(** Creates a domain for [cell], unless as many dedicated tasks as are allowed
    already have one. In that case [cell] is delayed: the first of those domains
    to finish its task runs [cell] next. A dedicated task therefore never
    occupies a worker, unless there is no dedicated domain at all. *)
and start_dedicated (cell : cell) =
  let action = update (fun s -> Scheduler.start_dedicated s (Start cell)) in
  match action with
  | Delay -> ()
  | Queue_in_pool -> enqueue (Start cell) ~first:false
  | Spawn_domain -> (
    let body () =
      adopt_minor_heap ();
      Context.set_dedicated ();
      run_dedicated (Start cell)
    in
    match spawn_dedicated body with
    | () -> ()
    | exception ((Failure _ | Sys_error _ | Out_of_memory) as exn) ->
      spawn_failed exn;
      (* As no domain could be created for it, the task is delayed. If no
         dedicated domain is left to run it, it is queued in the pool with the
         highest priority, together with the tasks that were delayed while its
         domain was being created. *)
      let orphans =
        update (fun s -> Scheduler.dedicated_not_spawned s (Start cell))
      in
      settled ();
      List.iter (fun item -> enqueue item ~first:false) orphans)

(** A domain created for dedicated tasks runs [item], then the delayed tasks
    until none is left. *)
and run_dedicated item =
  run_item item ~fiber:false;
  Atomic.set last_dedicated_finish (Backoff.now ());
  match update Scheduler.next_delayed with
  | Some item -> run_dedicated item
  | None -> settled ()

and worker () =
  adopt_minor_heap ();
  Context.enter_pool ();
  work ~wait:Backoff.first_wait

(** A worker with nothing to run sleeps until there is something to run. While
    tasks are suspended, any of which may be waiting for a promise that only a
    collection can find to be dropped, the worker sleeps for at most [wait]. It
    then collects, unless another domain has just done so, and sleeps for twice
    as long the next time. *)
and work ~wait =
  let seen = Sleep.collections () in
  Sys.poll_actions ();
  if Dropped.has_dropped ()
  then (
    (* The worker is not idle while it runs the callbacks of dropped promises.
       If it were counted as idle, a task started by a callback would be left to
       this worker, and so would not run until the callback returned. *)
    change Scheduler.worker_busy;
    drain_dropped ();
    change Scheduler.worker_idle;
    settled ());
  let item =
    update (fun s -> Scheduler.take s ~resolving:(Atomic.get Dropped.resolving))
  in
  match item with
  | Some item ->
    run_item item ~fiber:(Atomic.get fibers);
    change Scheduler.worker_idle;
    settled ();
    work ~wait:Backoff.first_wait
  | None ->
    let timed = Atomic.get suspended_tasks > 0 in
    let start = Backoff.now () in
    Sleep.with_lock Sleep.pool (fun () ->
        let s = Atomic.get scheduler in
        (* The dropped promises are checked last: a finaliser of this domain can
           only add one at a poll, and there is no poll between here and the
           wait. *)
        if
          (Scheduler.queued s = 0
          || Scheduler.at_capacity s ~resolving:(Atomic.get Dropped.resolving))
          && Sleep.collections () = seen
          && not (Dropped.has_dropped ())
        then Sleep.wait Sleep.pool (if timed then wait else -1));
    if timed && Backoff.now () - start >= wait
    then (
      ignore (Dropped.collect_for_promises () : bool);
      work ~wait:(Backoff.next_wait wait))
    else work ~wait

and drain_dropped () =
  if Dropped.has_dropped ()
  then (
    Atomic.incr Dropped.draining;
    let worker = Context.in_pool () in
    if worker
    then (
      Atomic.incr Dropped.resolving;
      (* An item that was queued while this worker counted as running a task
         may have been left for it. The callbacks may run for a long time, and
         may wait for that item, so the decision is made again now that this
         worker is not counted. *)
      allow_spawns ();
      call_worker
        (update (fun s ->
             Scheduler.call_worker s ~pending:(Scheduler.queued s)
               ~resolving:(Atomic.get Dropped.resolving))));
    let none = Done (carry (to_value None)) in
    let resolved =
      List.filter_map
        (fun cell -> Cell.conclude cell none)
        (Dropped.take_dropped ())
    in
    if not (List.is_empty resolved) then Sleep.wake_waiters ();
    List.iter
      (fun dependents ->
        List.iter notify dependents;
        Atomic.incr Dropped.dropped_resolved)
      resolved;
    if worker then Atomic.decr Dropped.resolving;
    Atomic.decr Dropped.draining;
    Sleep.wake_waiters ())

and run_queued () =
  match update Scheduler.take_queued with
  | None -> ()
  | Some item ->
    run_item item ~fiber:false;
    run_queued ()

and run_item item ~fiber =
  match item with
  | Resume suspended ->
    Context.slice (Some suspended) (fun () ->
        continue (Cell.continuation suspended.fiber) ())
  | Start cell -> (
    if not fiber
    then run cell
    else
      match Cell.claim cell with
      | None -> ()
      | Some job -> run_in_fiber cell job)

and run_in_fiber (cell : cell) job =
  let body_started = Atomic.make false in
  let body () =
    Atomic.set body_started true;
    run_claimed cell job
  in
  let handler = handler ~priority:(queue_priority cell.priority) in
  match Context.slice None (fun () -> start_fiber body () handler) with
  | () -> ()
  | exception Effect.Out_of_fibers when not (Atomic.get body_started) ->
    (* If no fiber is available for it, the task runs on the stack of this
       domain, which then sleeps when the task waits. *)
    starting cell (fun () -> run_claimed cell job)

(** What the worker does when its running task waits. *)
and handler ~priority : (unit, unit) Effect.Deep.handler =
  { retc = (fun () -> ());
    exnc = (fun exn -> raise exn);
    effc =
      (fun (type a) (eff : a Effect.t) ->
        match eff with
        | Suspend cells ->
          Some
            (fun (continuation : (a, unit) Effect.Deep.continuation) ->
              Atomic.incr suspended_tasks;
              let waiter =
                { waiting =
                    Some (Context.suspended continuation ~priority, cells)
                }
              in
              List.iter (fun cell -> add_dependent cell (Wake waiter)) cells;
              (* If one of [cells] had already finished, the task may have been
                 resumed before the waiter was added to all of them. *)
              if Option.is_none (Atomic.Loc.get [%atomic.loc waiter.waiting])
              then List.iter (fun cell -> Cell.unlink cell waiter) cells)
        | Yield ->
          Some
            (fun (continuation : (a, unit) Effect.Deep.continuation) ->
              (* What the task waits for is unknown, so all queued items go
                 first, regardless of their priority. The task being waited for
                 may be one of them, with a lower priority. *)
              let suspended = Context.suspended continuation ~priority:0 in
              if Scheduler.queued (Atomic.get scheduler) = 0
              then Backoff.pause ();
              enqueue (Resume suspended) ~first:false)
        | _ -> None)
  }

and run (cell : cell) =
  match Cell.claim cell with
  | None -> ()
  | Some job -> starting cell (fun () -> run_claimed cell job)

and run_claimed (cell : cell) job =
  match Cell.source_failure job with
  | Some exn -> finish cell (Failed exn)
  | None -> perform_claimed cell job

and perform_claimed (cell : cell) job =
  let outer = Context.exchange_current (Some cell) in
  let outcome =
    match in_extent (fun () -> Cell.perform_job job) with
    | outcome -> Ok outcome
    | exception exn ->
      report_failure exn ~what:(Cell.job_name job) ~priority:cell.priority;
      Error exn
  in
  Context.set_current outer;
  match outcome with
  | Ok (Value value) -> finish cell (Done (carry value))
  | Error exn -> finish cell (Failed (carry (to_value exn)))
  | Ok (Task next) -> forward cell next

(** Makes [cell] finish in the same way as [next]. *)
and forward (cell : cell) next = Option.iter notify (Cell.forward cell next)

and add_dependent (source : cell) dependent =
  Option.iter notify (Cell.add_dependent source dependent)

and finish (cell : cell) (final : state) =
  match Cell.conclude cell final with
  | None -> ()
  | Some dependents ->
    Sleep.wake_waiters ();
    List.iter notify dependents

let worker_blocks () =
  allow_spawns ();
  match update Scheduler.block with
  | Run_instead item -> Some item
  | Wake_idle_worker ->
    Sleep.wake_worker ();
    settled ();
    None
  | Spawn_extra_worker ->
    spawn_worker ();
    settled ();
    None
  | Sleep ->
    settled ();
    None

let worker_resumes () = change Scheduler.unblock
