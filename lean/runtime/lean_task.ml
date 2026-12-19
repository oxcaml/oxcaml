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

(** Lean's tasks, run by a pool of domains, as the task manager of Lean's
    runtime runs them.

    A task is a [cell]. Its [state] is [Pending] (waiting for its turn or for
    the task that it depends on, running, or a promise not yet resolved) until
    it becomes [Done] or [Failed], once ([finish]), which starts the tasks that
    depend on it. The state of the scheduler is one immutable record that
    [update] replaces; mutexes and condition variables are only used to sleep.

    A domain that waits for a task ([Task.get]) runs it if nothing has started
    it. Otherwise a task that runs in a fiber is taken off its worker: the wait
    performs [Suspend], the worker goes on with other tasks, and any worker
    resumes the task once one of the tasks that it waits for has finished. So
    a task may go from one domain to another at each wait, and what belongs to
    it ([context]) goes with it. A task that runs on the stack of its worker
    sleeps there instead.

    The type checker checks this file against data races, except where a mode
    crossing is argued ([fiber], [start_fiber]) and for the Lean values that
    the tasks carry, which are of type [Lean_share.t]: what makes it safe to
    give those to another domain is argued there. *)

[@@@alert "-unstable"]

type value = Lean_share.t

(** The rest of a task that waits. Only the worker that takes it from a queue
    ever resumes it, once, and what the stack of a task can reach is what the
    task could reach while it ran: the worker that it leaves keeps nothing of
    it. The type checker is not told any of this; it is what makes the mode
    crossing sound. *)
type fiber : value mod portable contended =
  { continuation : (unit, unit) Effect.Deep.continuation }
[@@unsafe_allow_any_mode_crossing]

(** The standard streams that the task being run has replaced (see
    [Lean_io]). One domain at a time uses them: the one that runs the task.
    That domain hands them to the synchronous tasks that it runs on its own
    stack (and, without a pool, to every task that it runs), and takes them
    back afterwards; a new task of the pool starts without any ([slice],
    [without_streams]). So each is a [Lean_share.t] that only one domain at a
    time can reach. *)
type streams =
  { input : Lean_share.t option;
    output : Lean_share.t option;
    error : Lean_share.t option
  }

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
      }  (** The same, where [f] returns a task to wait for. *)
  | Forward of cell  (** The value of a task that has finished. *)

and stage =
  | Waiting of job
      (** In a queue, or the task that it depends on is not finished. *)
  | Running
  | Promised  (** Finished by resolving a promise. *)

and state =
  | Done of value
  | Failed of value  (** The exception that the task raised. *)
  | Pending of
      { stage : stage;
        dependents : dependent list
            (** What to start when this task finishes, the last one added
                first: the order in which they are started, as in Lean. The
                synchronous ones run in that order where this one finishes;
                the others are queued in that order, and run as the pool
                takes them. *)
      }

(** What to do when a task finishes. *)
and dependent =
  | Then of cell  (** Start this task. *)
  | Wake of waiter  (** Resume the task that waits, unless it has been. *)
  | Forget of registration
      (** The task of a promise: take it off the promises that may be
          dropped, which are not to keep its value alive. *)

(** Something for the pool to run. *)
and item =
  | Start of cell
  | Resume of suspended

(** A task that waits, off the stack of any worker. *)
and suspended =
  { fiber : fiber;
    rank : int;  (** The priority of the task. *)
    current : cell option;
    streams : streams;
    held : int  (** What it holds ([Lean_ref.held]). *)
  }

(** A task that waits for one of several tasks to finish, with each of them. *)
and waiter =
  { mutable waiting : (suspended * cell list) option [@atomic]
        (** The task and those that it waits for, taken by the first of them
            to finish, which resumes the task: the others, which may live on,
            then keep nothing of it. *)
  }

(** What the promises that may be dropped ([promises]) hold of one of them:
    its task, until it has finished. *)
and registration = { mutable pending : cell option [@atomic] }

and cell =
  { mutable mark : Lean_mark.t; [@atomic] [@warning "-unused-field"]
        (** The first field, where [Lean_share] looks for it: only the task of
            [Task.pure] is ever not shared. Nothing here reads it. *)
    mutable state : state; [@atomic]
    mutable canceled : bool; [@atomic]
    priority : int
  }

type 'a t = cell

(* Priorities, as in Lean: the queues of the pool, then tasks that get a domain
   of their own, and tasks that run where the task that they depend on
   finishes. *)

let max_priority = 8

let dedicated = max_priority + 1

let synchronous = -1

let priority_of_nat (priority : Obj.t) =
  if Obj.is_int priority && (Obj.obj priority : int) <= max_priority
  then Int.max 0 (Obj.obj priority : int)
  else dedicated

(* The scheduler *)

type queue =
  { front : item list;
    back : item list
  }

type scheduler =
  { queues : queue list;  (** By priority, the highest first. *)
    queued : int;
    workers : int;  (** The domains of the pool. *)
    idle : int;  (** Those not running a task. *)
    blocked : int;
        (** Those asleep inside a task that could not be taken off them. *)
    dedicated_running : int;
    worker_limit : int;
        (** No more domains than this are made for the pool, whatever happens.
        *)
    shutting_down : bool
  }

(* A new domain starts with the minor heap that the program was started with,
   whatever the first domain has since been given. One that runs tasks grows
   it to the size that the domain that started the task manager had then, if
   that is larger, and never makes it smaller. Small minor heaps make every
   domain stop for collections far more often. *)
let minor_heap_words = Atomic.make 0

let record_minor_heap () =
  Atomic.set minor_heap_words (Gc.get ()).minor_heap_size

let adopt_minor_heap () =
  let words = Atomic.get minor_heap_words in
  let params = Gc.get () in
  if words > params.minor_heap_size
  then Gc.set { params with minor_heap_size = words }

(** The number of workers that may run tasks at once: [LEAN_NUM_THREADS], or one
    fewer than the processors, the main domain being one more. *)
let max_workers =
  match Option.bind (Sys.getenv_opt "LEAN_NUM_THREADS") int_of_string_opt with
  | Some n -> max 0 n
  | None ->
    max 1 ((Domain.recommended_domain_count [@alert "-use_multicore"]) () - 1)

(** OxCaml allows 128 domains by default. This leaves some for tasks with a
    domain of their own. *)
let hard_worker_limit = 96

let no_tasks = { front = []; back = [] }

let scheduler =
  Atomic.make
    { queues = List.init (max_priority + 1) (fun _ -> no_tasks);
      queued = 0;
      workers = 0;
      idle = 0;
      blocked = 0;
      dedicated_running = 0;
      worker_limit = hard_worker_limit;
      shutting_down = false
    }

(** Replaces the state [s] of the scheduler by [fst (f s)], atomically, and
    returns [snd (f s)]. *)
let rec update f =
  let old = Atomic.get scheduler in
  let next, result = f old in
  if Atomic.compare_and_set scheduler old next then result else update f

let[@inline] running s = s.workers - s.idle - s.blocked

(** Whether the program has asked for tasks to run in parallel. Lean's programs
    call [lean_init_task_manager] when their modules have been initialised;
    until then, in Lean too, a task runs where it is created. That is what makes
    it sound to share the constants of the modules as they are initialised: no
    other domain exists yet. *)
let started = Atomic.make false

(** Whether the tasks of the pool run in fibers. *)
let fibers = Atomic.make false

(** The size of the stack of a fiber is fixed when the program starts: it is
    the runtime's [Xfiber_stack_size] parameter. The tasks of the pool only run
    in fibers if that gives them as much stack as a domain has
    ([Xmain_stack_size]): Lean code recurses deeply. Otherwise a task runs on
    the stack of its worker, which sleeps where the task waits, and, as in
    Lean, the pool may run one more worker while it does; only once there are
    no more domains to be had do tasks run in fibers, on the workers that
    sleep. *)
let init () =
  record_minor_heap ();
  let limit = (Gc.get ()).stack_limit in
  let size parameter = min limit (Gc.Tweak.get parameter) in
  Atomic.set fibers (size "fiber_stack_size" >= size "main_stack_size");
  Atomic.set started true

(** Whether there is no pool: none was asked for, or the runtime cannot make
    domains (OxCaml must be configured with [--enable-multidomain] for that).
    Tasks then run where they are started, as soon as they can. *)
let[@inline] serial () =
  (not (Atomic.get started))
  || max_workers = 0
  || (Atomic.get scheduler).worker_limit = 0

let push queue item ~first =
  if first
  then { queue with front = item :: queue.front }
  else { queue with back = item :: queue.back }

let pop queue =
  match queue.front, queue.back with
  | item :: front, _ -> Some (item, { queue with front })
  | [], [] -> None
  | [], (_ :: _ as back) -> (
    match List.rev back with
    | item :: front -> Some (item, { front; back = [] })
    | [] -> None)

let rec pop_first = function
  | [] -> None
  | queue :: queues -> (
    match pop queue with
    | Some (item, queue) -> Some (item, queue :: queues)
    | None ->
      Option.map
        (fun (item, queues) -> item, queue :: queues)
        (pop_first queues))

(** [first] puts [item] before what is queued with its priority. *)
let enqueued s item ~first =
  let priority =
    match item with
    | Start cell -> cell.priority
    | Resume suspended -> suspended.rank
  in
  let index = Int.max 0 (max_priority - priority) in
  { s with
    queues =
      List.mapi
        (fun i q -> if i = index then push q item ~first else q)
        s.queues;
    queued = s.queued + 1
  }

(* Sleeping. [pool] is where workers with nothing to run sleep; [done_] is
   where whoever waits for a task to finish, or for the pool to become quiet,
   sleeps. Each is a mutex and a condition variable, whose wait can end after
   a while (see [lean_spawn.c]). A state is always changed first, and those
   who might be waiting for the change are woken with the mutex held; they
   look at the state with the mutex held before they sleep. *)

type sleep_place = int

let pool : sleep_place = 0

let done_ : sleep_place = 1

external sleep_lock : sleep_place -> unit @@ portable = "lean_sleep_lock"

external sleep_unlock : sleep_place -> unit @@ portable
  = "lean_sleep_unlock"

(** Waits to be woken, or for at most [nanos] nanoseconds unless that is
    negative, with the mutex held. *)
external sleep_wait : sleep_place -> int -> unit @@ portable
  = "lean_sleep_wait"

external sleep_signal : sleep_place -> unit @@ portable
  = "lean_sleep_signal"

external sleep_broadcast : sleep_place -> unit @@ portable
  = "lean_sleep_broadcast"

external now_nanos : unit -> (int64[@unboxed]) @@ portable
  = "lean_monotonic_nanos_bytecode" "lean_monotonic_nanos"

(** Nanoseconds of a clock that is never set, for differences. *)
let now () = Int64.to_int (now_nanos ())

(** How many domains are, or are about to be, asleep in [done_]. *)
let waiters = Atomic.make 0

let wake_worker () =
  sleep_lock pool;
  sleep_signal pool;
  sleep_unlock pool

let wake_workers () =
  sleep_lock pool;
  sleep_broadcast pool;
  sleep_unlock pool

let wake_waiters () =
  if Atomic.get waiters > 0
  then (
    sleep_lock done_;
    sleep_broadcast done_;
    sleep_unlock done_)

(** Counts the collections run to find the promises that have been dropped. A
    domain that has polled since the count was last read is not to sleep before
    polling again: the finalisers of the domain, which a collection that
    another domain ran has left to be run then, may have done something. *)
let collections = Atomic.make 0

(** Sleeps until [finished ()], or for at most [nanos] nanoseconds if given. *)
let sleep_until ?nanos finished =
  let deadline = Option.map (fun nanos -> now () + nanos) nanos in
  Atomic.incr waiters;
  let rec sleep () =
    let seen = Atomic.get collections in
    Sys.poll_actions ();
    sleep_lock done_;
    let finished = finished () in
    (* How long to sleep for, if at all: -1 is until woken. *)
    let left =
      match deadline with
      | None -> Some (-1)
      | Some deadline ->
        let left = deadline - now () in
        if left > 0 then Some left else None
    in
    if (not finished) && Atomic.get collections = seen
    then Option.iter (sleep_wait done_) left;
    sleep_unlock done_;
    let over =
      match deadline with None -> false | Some deadline -> now () >= deadline
    in
    if not (finished || over) then sleep ()
  in
  sleep ();
  Atomic.decr waiters

(* What each domain is doing *)

type context =
  { mutable current : cell option; [@atomic]  (** The task being run. *)
    mutable streams : streams; [@atomic]
    mutable in_fiber : bool; [@atomic]
        (** Whether what runs can be taken off the domain when it waits. *)
    mutable in_pool : bool; [@atomic]  (** Whether the domain is a worker. *)
    mutable dedicated : bool [@atomic]
        (** Whether the domain was made for one task. *)
  }

let no_streams = { input = None; output = None; error = None }

let context_key =
  Domain.Safe.DLS.new_key (fun () ->
      { current = None;
        streams = no_streams;
        in_fiber = false;
        in_pool = false;
        dedicated = false
      })

(** Not to be kept across anything that may wait: the task may go on in
    another domain. *)
let[@inline] context () = Domain.Safe.DLS.get context_key

let streams () = Atomic.Loc.get [%atomic.loc (context ()).streams]

let set_streams streams =
  Atomic.Loc.set [%atomic.loc (context ()).streams] streams

(* Fibers. The standard library does not say that these functions may be used
   by any domain, as they may: they only touch the stack of the domain that
   calls them. *)

type _ Effect.t +=
  | Suspend : cell list -> unit Effect.t
        (** Performed by a task to wait until one of the tasks has finished.
        *)

let start_fiber :
    ((unit -> unit) -> unit -> (unit, unit) Effect.Deep.handler -> unit)
    @ portable =
  Obj.magic_portable Effect.Deep.match_with

let continue :
    ((unit, unit) Effect.Deep.continuation -> unit -> unit) @ portable =
  Obj.magic_portable Effect.Deep.continue

let perform : (unit Effect.t -> unit) @ portable =
  Obj.magic_portable (Effect.perform [@alert "-unsafe_effects"])

(* A stack overflow is an asynchronous exception, which only a handler set up by
   [Sys.with_async_exns] catches, for the whole domain whatever fiber it runs.
   Lean aborts the program whose stack overflows on any thread, so the body of
   each domain of the pool is run in one. *)
let with_async_exns : ((unit -> unit) -> unit) @ portable =
  Obj.magic_portable Sys.with_async_exns

let in_domain (body : unit -> unit) () =
  match with_async_exns body with
  | () -> ()
  | exception Stack_overflow -> Lean_exit.stack_overflow ()

(** [body ()], and then [over ()], whatever happens: an asynchronous exception
    that [body] raises, such as [Sys.Break] from a finaliser or a signal
    handler, is raised again from here as an ordinary one, except a stack
    overflow, which ends the program as [in_domain] does. *)
let until_over (body : unit -> unit) ~over =
  match with_async_exns body with
  | () -> over ()
  | exception Stack_overflow -> Lean_exit.stack_overflow ()
  | exception exn ->
    over ();
    raise exn

(* Lean closures *)

(** [f], a Lean closure, applied to [x]. *)
let[@inline] apply (f : value) (x : Obj.t) : Obj.t =
  (Obj.obj (Lean_share.get f) : Obj.t -> Obj.t) x

(** The same for a closure that returns an [IO] action, which is run. *)
let[@inline] apply_io (f : value) (x : Obj.t) : Obj.t =
  (Obj.obj (Lean_share.get f) : Obj.t -> unit -> Obj.t) x ()

(* Tasks *)

let new_cell stage ~priority =
  { mark = Lean_mark.task_shared;
    state = Pending { stage; dependents = [] };
    canceled = false;
    priority
  }

let pure (value : 'a) : 'a t =
  { mark = Lean_mark.task_local;
    state = Done (Lean_share.local (Obj.repr value));
    canceled = false;
    priority = 0
  }

let[@inline] finished cell =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done _ | Failed _ -> true
  | Pending _ -> false

(** The value of a task that has finished. *)
let result cell =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done value -> Lean_share.get value
  | Failed exn -> raise (Obj.obj (Lean_share.get exn) : exn)
  | Pending { stage; _ } ->
    failwith
      (Printf.sprintf
         "Lean_task.result: expected a finished task, found one that %s \
          (priority %d)"
         (match stage with
         | Waiting _ -> "waits for its turn or for another task"
         | Running -> "runs"
         | Promised -> "is a promise not yet resolved")
         cell.priority)

(** Whether a job can be run now. *)
let ready = function
  | Run _ -> true
  | Map { source; _ } | Bind { source; _ } | Forward source -> finished source

type outcome =
  | Value of Obj.t
  | Task of cell

let perform_job = function
  | Run f -> Value (apply f (Obj.repr ()))
  | Map { f; source; io = false } -> Value (apply f (result source))
  | Map { f; source; io = true } -> Value (apply_io f (result source))
  | Bind { f; source; io = false } -> Task (Obj.obj (apply f (result source)))
  | Bind { f; source; io = true } -> Task (Obj.obj (apply_io f (result source)))
  | Forward source -> Value (result source)

(** Reports an exception that a task raised, which Lean code does not do:
    OxCaml code that Lean code called raised it. [what] says which operation
    made the task. Nothing escapes: a report that cannot be written (standard
    error may be closed) must not stop the task from finishing. A task that
    runs out of memory ends the program, as in Lean. *)
let report_failure exn ~what ~priority =
  match exn with
  | Out_of_memory -> Lean_exit.internal_panic "out of memory"
  | _ -> (
    let backtrace =
      match Printexc.get_backtrace () with
      | "" -> ""
      | backtrace -> "\n" ^ backtrace
    in
    try
      Lean_exit.prerr_line
        (Printf.sprintf "Lean runtime: a task (%s, priority %d) raised %s%s"
           what priority (Printexc.to_string exn) backtrace)
    with _ -> ())

let job_name = function
  | Run _ -> "Task.spawn"
  | Map { io = false; _ } -> "Task.map"
  | Map { io = true; _ } -> "IO.mapTask"
  | Bind { io = false; _ } | Forward _ -> "Task.bind"
  | Bind { io = true; _ } -> "IO.bindTask"

(** The failure of the task whose value [job] uses, which is then the failure of
    [job] too: it has been reported. *)
let source_failure = function
  | Run _ -> None
  | Map { source; _ } | Bind { source; _ } | Forward source -> (
    match Atomic.Loc.get [%atomic.loc source.state] with
    | Failed exn -> Some exn
    | Done _ | Pending _ -> None)

(* Promises that have been dropped. The finaliser of a promise runs wherever its
   domain happens to allocate or poll, with locks held perhaps, so all it does
   is to put the task of the promise here. Whoever next reaches a place where
   tasks may be finished ([drain_dropped]) resolves it. *)

let dropped : cell list Atomic.t = Atomic.make []

let rec drop cell =
  let old = Atomic.get dropped in
  if not (Atomic.compare_and_set dropped old (cell :: old)) then drop cell

let[@inline] has_dropped () =
  match Atomic.get dropped with [] -> false | _ :: _ -> true

(** How many dropped promises have been resolved to [none], and how many
    domains are resolving some ([drain_dropped]). A promise is counted once
    whatever it lets go on can be seen to be running or queued: [finalize]
    relies on that. *)
let dropped_resolved = Atomic.make 0

let draining = Atomic.make 0

(** How many promises have not finished. *)
let unresolved = Atomic.make 0

(* The promises that may not be resolved yet, each with a weak pointer to it.
   The finaliser of a promise is run by the domain that made it, at its next
   poll, which may be a long time coming for a domain that sleeps; but once a
   collection has found a promise unreachable, any domain sees that its weak
   pointer is empty ([collect]). A promise that has been resolved lets go of
   its task at once, so that its value is not kept alive, and is taken off
   later. *)
type registered : value mod portable contended =
  { promise : Obj.t Weak.t;
    registration : registration
  }
[@@unsafe_allow_any_mode_crossing
  "The weak pointer is set before the entry is published, and only checked
   afterwards, which any domain may do."]

let promises : registered list Atomic.t = Atomic.make []

(** How many promises [promises] holds, and how many it held when it was last
    swept. *)
let registered = Atomic.make 0

let swept = Atomic.make 0

(** Takes the promises that have been resolved off [promises], and puts those
    that have been found unreachable with the dropped ones, whose number it
    returns. *)
let sweep_promises () =
  let found = ref 0 in
  let all = Atomic.exchange promises [] in
  let kept =
    List.filter
      (fun r ->
        match Atomic.Loc.get [%atomic.loc r.registration.pending] with
        | None -> false
        | Some task ->
          if finished task
          then false
          else if Weak.check r.promise 0
          then true
          else (
            drop task;
            incr found;
            false))
      all
  in
  (* What was registered meanwhile is added to what is kept, not the other
     way round: only that is copied. *)
  let rec put_back kept =
    if not (Atomic.compare_and_set promises [] kept)
    then put_back (List.rev_append (Atomic.exchange promises []) kept)
  in
  put_back kept;
  let count = List.length kept in
  Atomic.set registered count;
  Atomic.set swept count;
  !found

let register (promise : Obj.t) registration =
  let weak = Weak.create 1 in
  Weak.set weak 0 (Some promise);
  let entry = { promise = weak; registration } in
  let rec push () =
    let old = Atomic.get promises in
    if not (Atomic.compare_and_set promises old (entry :: old)) then push ()
  in
  push ();
  if Atomic.fetch_and_add registered 1 > 2 * Int.max 1000 (Atomic.get swept)
  then ignore (sweep_promises () : int)

(** The longest that a domain that waits for something that only a collection
    may bring goes without one, in nanoseconds; it starts at a hundredth of a
    second, and is doubled each time. *)
let longest_wait = 1_000_000_000

let first_wait = 10_000_000

let next_wait wait = Int.min longest_wait (2 * wait)

(** When the last collection ended, and how long it took, in nanoseconds: the
    time that it took, or the processor time of the program meanwhile, if that
    is longer, as it is when many domains take part in the collection. *)
let last_collection = Atomic.make (0, 0)

(** How many collections run. One that is only due to time
    ([collect_after]) starts only when none does, and claims this. *)
let collecting = Atomic.make 0

(** How long after the last collection the next one that waits for a dropped
    promise is due ([collect_for_promises]), for the whole program. *)
let promise_wait = Atomic.make first_wait

(** [collect ()], once [collecting] counts it, which it stops doing when the
    collection is over, even if a finaliser raises an exception in it
    ([until_over]). *)
let rec collect_claimed () =
  until_over collection ~over:(fun () -> Atomic.decr collecting)

and collection () =
  let start = now () in
  let start_cpu = Sys.time () in
  Gc.full_major ();
  if sweep_promises () > 0 then Atomic.set promise_wait first_wait;
  Atomic.incr collections;
  wake_workers ();
  wake_waiters ();
  let stop = now () in
  let cpu = Float.to_int ((Sys.time () -. start_cpu) *. 1e9) in
  Atomic.set last_collection (stop, Int.max cpu (stop - start))

(** A full collection, after which the promises that it found unreachable
    are with the dropped ones, and the handles of [Lean_io] that it found
    unreachable are closed or will be when the domains that made them poll,
    which they are woken to do. *)
let collect () =
  Atomic.incr collecting;
  collect_claimed ()

(** [collect ()], if no collection runs, [wait] nanoseconds have passed since
    the last one ended, and ten times as long as that took, so that these
    collections take at most about a tenth of the time, and of one processor.
    Returns whether it collected. *)
let collect_after ~wait =
  if Atomic.compare_and_set collecting 0 1
  then (
    let ended, took = Atomic.get last_collection in
    if now () - ended >= Int.max wait (10 * took)
    then (
      collect_claimed ();
      true)
    else (
      Atomic.decr collecting;
      false))
  else false

(** [collect_after] at most every hundredth of a second. *)
let collect_if_due () = collect_after ~wait:first_wait

(** [collect_after] for whoever waits for something that only a dropped
    promise may bring: once a hundredth of a second has passed, then twice as
    long each time, up to a second, for the whole program, until a collection
    finds a dropped promise. Every wait goes through here. A program with no
    promise that has not been resolved has none to find, and never collects
    here. *)
let collect_for_promises () =
  let wait = Atomic.get promise_wait in
  if Atomic.get unresolved > 0 && collect_after ~wait
  then (
    ignore
      (Atomic.compare_and_set promise_wait wait (next_wait wait) : bool);
    true)
  else false

(** How many tasks are suspended in [wait_for], off any domain. *)
let suspended_tasks = Atomic.make 0

(** How many domains that are not of the pool sleep in [wait_for]. *)
let outside_waiting = Atomic.make 0

(** Changes when the pool may have become quiet while such a domain sleeps. *)
let quiet_epoch = Atomic.make 0

(** Whether the main domain sleeps in [wait_for], or waits for the tasks at the
    end of the program: it does not resolve a promise meanwhile. *)
let main_asleep = Atomic.make false

(** Whether nothing is running or about to run that could finish a task. The
    tasks with domains of their own that sleep are not counted. *)
let quiet s = s.queued = 0 && running s = 0 && s.dedicated_running = 0

(** To be called by whoever may have made the pool quiet: a domain that waits
    for that, or for a task that only a dropped promise can finish now, is told.
*)
let settled () =
  let s = Atomic.get scheduler in
  let outside = Atomic.get outside_waiting > 0 in
  if quiet s && outside then Atomic.incr quiet_epoch;
  if s.shutting_down || (quiet s && outside) then wake_waiters ()

(** Whether something is queued that only a worker which sleeps inside a task
    can run: there are no more domains to be had, and every worker sleeps. *)
let needs_help s =
  s.queued > 0 && s.idle = 0 && s.workers >= s.worker_limit && running s = 0

(** Runs [f], which starts or resumes a fiber, with what belongs to the task
    [resumed] in the place of what belongs to this domain, or, for a new task,
    with no redirected streams. *)
let slice (resumed : suspended option) f =
  let context = context () in
  let current = Atomic.Loc.get [%atomic.loc context.current] in
  let streams = Atomic.Loc.get [%atomic.loc context.streams] in
  let in_fiber = Atomic.Loc.get [%atomic.loc context.in_fiber] in
  let held = Lean_ref.held () in
  (match resumed with
  | None ->
    Atomic.Loc.set [%atomic.loc context.streams] no_streams;
    Lean_ref.set_held 0
  | Some suspended ->
    Atomic.Loc.set [%atomic.loc context.current] suspended.current;
    Atomic.Loc.set [%atomic.loc context.streams] suspended.streams;
    Lean_ref.set_held suspended.held);
  Atomic.Loc.set [%atomic.loc context.in_fiber] true;
  let restore () =
    Atomic.Loc.set [%atomic.loc context.current] current;
    Atomic.Loc.set [%atomic.loc context.streams] streams;
    Atomic.Loc.set [%atomic.loc context.in_fiber] in_fiber;
    Lean_ref.set_held held
  in
  match f () with
  | () -> restore ()
  | exception exn ->
    restore ();
    raise exn

(** [f ()], run with no redirected streams by what has them: a new task starts
    with none, even where it runs on the stack of a task that waits for it.
    The streams are given back afterwards to whatever runs then, which may be
    in another domain. *)
let without_streams f =
  let streams = streams () in
  set_streams no_streams;
  match f () with
  | result ->
    set_streams streams;
    result
  | exception exn ->
    set_streams streams;
    raise exn

(** The same for the start of [cell] on the stack of this domain. As in Lean,
    a synchronous task runs with the streams of where the task that it depends
    on finishes, and, without a pool, a task with those of where it starts. *)
let starting (cell : cell) f =
  if cell.priority = synchronous || serial () then f () else without_streams f

(** The task that the fiber of this domain was running, which has just been
    suspended as [continuation]. *)
let suspended continuation ~priority =
  let context = context () in
  { fiber = { continuation };
    rank = priority;
    current = Atomic.Loc.get [%atomic.loc context.current];
    streams = Atomic.Loc.get [%atomic.loc context.streams];
    held = Lean_ref.held ()
  }

(** Claims [cell] if it can run and nothing else has started it. *)
let rec claim (cell : cell) =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done _ | Failed _ | Pending { stage = Running | Promised; _ } -> None
  | Pending { stage = Waiting job; dependents } as old ->
    if not (ready job)
    then None
    else if
      Atomic.Loc.compare_and_set [%atomic.loc cell.state] old
        (Pending { stage = Running; dependents })
    then Some job
    else claim cell

(** Says on standard error, once, that a domain could not be made, unless
    [message], that of the [Failure] that [Domain.spawn] raised, says that
    there are no more domains to be had ([caml_domain_spawn]): a hook that the
    host installed with [Domain.before_first_spawn] may have failed. The pool
    makes do without the domain in any case. *)
let spawn_failed =
  let reported = Atomic.make false in
  fun message ->
    let capacity =
      String.equal message "failed to allocate domain"
      || String.equal message "domain creation not allowed during shutdown"
      || String.starts_with ~prefix:"failed to create domain thread" message
    in
    if (not capacity) && not (Atomic.exchange reported true)
    then
      try
        Lean_exit.prerr_line
          ("Lean runtime: a domain for tasks could not be made: " ^ message)
      with _ -> ()

(** Makes [item] start: in the queue of its priority (waking or creating a
    worker for it), in a domain of its own, or here and now. *)
let rec start item =
  match item with
  | Start cell ->
    if cell.priority = synchronous || serial ()
    then run cell
    else if cell.priority = dedicated
    then start_dedicated cell
    else enqueue item ~first:false
  | Resume _ -> enqueue item ~first:true

(** Resumes the task of [waiter] if it still waits. *)
and wake waiter =
  match Atomic.Loc.exchange [%atomic.loc waiter.waiting] None with
  | None -> ()
  | Some (suspended, sources) ->
    Atomic.decr suspended_tasks;
    List.iter (fun source -> unlink source waiter) sources;
    start (Resume suspended)

(** Takes [waiter] off the tasks to resume when [source] finishes. *)
and unlink (source : cell) waiter =
  match Atomic.Loc.get [%atomic.loc source.state] with
  | Done _ | Failed _ -> ()
  | Pending { stage; dependents } as old ->
    let other = function
      | Wake w -> w != waiter
      | Then _ | Forget _ -> true
    in
    if not (List.for_all other dependents)
    then
      if
        not
          (Atomic.Loc.compare_and_set [%atomic.loc source.state] old
             (Pending { stage; dependents = List.filter other dependents }))
      then unlink source waiter

and notify = function
  | Then cell -> start (Start cell)
  | Wake waiter -> wake waiter
  | Forget registration -> (
    match Atomic.Loc.exchange [%atomic.loc registration.pending] None with
    | Some _ -> Atomic.decr unresolved
    | None -> ())

and enqueue item ~first =
  let action =
    update (fun s ->
        if s.worker_limit = 0
        then s, `Run
        else
          let s = enqueued s item ~first in
          if s.idle >= s.queued
          then s, `Wake
          else if
            s.workers - s.blocked < max_workers && s.workers < s.worker_limit
          then { s with workers = s.workers + 1; idle = s.idle + 1 }, `Spawn
          else if s.idle > 0
          then s, `Wake
          else if needs_help s
          then s, `Ask
          else s, `Nothing)
  in
  match action with
  | `Run -> run_item item ~fiber:false
  | `Wake -> wake_worker ()
  | `Spawn -> spawn_worker ()
  | `Ask -> wake_waiters ()
  | `Nothing -> ()

and spawn_worker () =
  match (Domain.Safe.spawn [@alert "-use_multicore"]) (in_domain worker) with
  | (_ : unit Domain.t) -> ()
  | exception Failure message ->
    spawn_failed message;
    (* There are no more domains to be had. If there are none at all, whatever
       is queued is run here. *)
    let workers =
      update (fun s ->
          let left = s.workers - 1 in
          let idle = s.idle - 1 in
          { s with workers = left; idle; worker_limit = left }, left)
    in
    if workers = 0 then run_queued () else wake_waiters ()

and count_dedicated change =
  update (fun s ->
      { s with dedicated_running = s.dedicated_running + change }, ())

and start_dedicated (cell : cell) =
  count_dedicated 1;
  let finish () =
    count_dedicated (-1);
    settled ()
  in
  let body () =
    adopt_minor_heap ();
    Atomic.Loc.set [%atomic.loc (context ()).dedicated] true;
    run cell;
    finish ()
  in
  match (Domain.Safe.spawn [@alert "-use_multicore"]) (in_domain body) with
  | (_ : unit Domain.t) -> ()
  | exception Failure message ->
    spawn_failed message;
    (* Without a domain for it, the task is queued in the pool, with the
       highest priority. *)
    finish ();
    enqueue (Start cell) ~first:false

and worker () =
  adopt_minor_heap ();
  Atomic.Loc.set [%atomic.loc (context ()).in_pool] true;
  work ~wait:first_wait

(** A worker with nothing to run sleeps until there is something. While tasks
    are suspended, one of which may wait for a promise that only a collection
    can find dropped, it sleeps for [wait] at most, and then collects, unless
    another domain has just done so, and sleeps twice as long next time. *)
and work ~wait =
  let seen = Atomic.get collections in
  Sys.poll_actions ();
  drain_dropped ();
  let item =
    update (fun s ->
        if s.queued = 0 || running s >= max_workers
        then s, None
        else
          match pop_first s.queues with
          | None -> s, None
          | Some (item, queues) ->
            ( { s with queues; queued = s.queued - 1; idle = s.idle - 1 },
              Some item ))
  in
  match item with
  | Some item ->
    run_item item ~fiber:(Atomic.get fibers);
    update (fun s -> { s with idle = s.idle + 1 }, ());
    settled ();
    work ~wait:first_wait
  | None ->
    let timed = Atomic.get suspended_tasks > 0 in
    let start = now () in
    sleep_lock pool;
    let s = Atomic.get scheduler in
    (* The dropped promises are looked at last: a finaliser of this domain can
       only add one at a poll, and there is none from here to the wait. *)
    if
      (s.queued = 0 || running s >= max_workers)
      && Atomic.get collections = seen
      && not (has_dropped ())
    then sleep_wait pool (if timed then wait else -1);
    sleep_unlock pool;
    if timed && now () - start >= wait
    then (
      ignore (collect_for_promises () : bool);
      work ~wait:(next_wait wait))
    else work ~wait

(** Resolves the promises that have been dropped, as Lean does, to [none]: all
    of those that it takes, before it starts what depends on any of them, so
    that a callback on one, which may wait or poll for another, never finds
    that other one held here unresolved. Only called where Lean code holds no
    lock of the runtime (see [finalize]). *)
and drain_dropped () =
  if has_dropped ()
  then (
    Atomic.incr draining;
    let none = Done (Lean_share.share (Obj.repr None)) in
    let resolved =
      List.filter_map
        (fun cell -> conclude cell none)
        (List.rev (Atomic.exchange dropped []))
    in
    if not (List.is_empty resolved) then wake_waiters ();
    List.iter
      (fun dependents ->
        List.iter notify dependents;
        Atomic.incr dropped_resolved)
      resolved;
    Atomic.decr draining;
    wake_waiters ())

and run_queued () =
  let item =
    update (fun s ->
        match pop_first s.queues with
        | None -> s, None
        | Some (item, queues) ->
          { s with queues; queued = s.queued - 1 }, Some item)
  in
  match item with
  | None -> ()
  | Some item ->
    run_item item ~fiber:false;
    run_queued ()

(** Runs [item], a task that starts in a fiber of its own if [fiber]. *)
and run_item item ~fiber =
  match item with
  | Resume suspended ->
    slice (Some suspended) (fun () -> continue suspended.fiber.continuation ())
  | Start cell -> (
    if not fiber
    then run cell
    else
      match claim cell with
      | None -> ()
      | Some job -> run_in_fiber cell job)

and run_in_fiber (cell : cell) job =
  let started = Atomic.make false in
  let body () =
    Atomic.set started true;
    run_claimed cell job
  in
  let handler = handler ~priority:cell.priority in
  match slice None (fun () -> start_fiber body () handler) with
  | () -> ()
  | exception Effect.Out_of_fibers when not (Atomic.get started) ->
    (* Without a stack for it, the task runs on that of this domain, which
       sleeps where the task waits. *)
    starting cell (fun () -> run_claimed cell job)

(** What the worker does when the task that it runs waits. *)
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
                { waiting = Some (suspended continuation ~priority, cells) }
              in
              List.iter (fun cell -> add_dependent cell (Wake waiter)) cells;
              (* If one of [cells] had finished, the task may have been
                 resumed before the last of them were told. *)
              if Option.is_none (Atomic.Loc.get [%atomic.loc waiter.waiting])
              then List.iter (fun cell -> unlink cell waiter) cells)
        | Lean_ref.Yield ->
          Some
            (fun (continuation : (a, unit) Effect.Deep.continuation) ->
              (* What the task waits for is not known: everything that is
                 queued goes first, whatever its priority. The task that it
                 waits for may be one of those, with a lower priority. *)
              let suspended = suspended continuation ~priority:0 in
              if (Atomic.get scheduler).queued = 0 then Unix.sleepf 0.000_05;
              enqueue (Resume suspended) ~first:false)
        | _ -> None)
  }

(** Runs [cell] if it can run and nothing else has started it. *)
and run (cell : cell) =
  match claim cell with
  | None -> ()
  | Some job -> starting cell (fun () -> run_claimed cell job)

and run_claimed (cell : cell) job =
  match source_failure job with
  | Some exn -> finish cell (Failed exn)
  | None -> perform_claimed cell job

and perform_claimed (cell : cell) job =
  let outer =
    Atomic.Loc.exchange [%atomic.loc (context ()).current] (Some cell)
  in
  let outcome =
    match perform_job job with
    | outcome -> Ok outcome
    | exception exn ->
      report_failure exn ~what:(job_name job) ~priority:cell.priority;
      Error exn
  in
  Atomic.Loc.set [%atomic.loc (context ()).current] outer;
  match outcome with
  | Ok (Value value) -> finish cell (Done (Lean_share.share value))
  | Error exn -> finish cell (Failed (Lean_share.share (Obj.repr exn)))
  | Ok (Task next) -> forward cell next

(** [cell] is to finish as [next] does. *)
and forward (cell : cell) next =
  Lean_share.share_value (Obj.repr next);
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done _ | Failed _ -> ()
  | Pending { dependents; _ } as old ->
    if
      Atomic.Loc.compare_and_set [%atomic.loc cell.state] old
        (Pending { stage = Waiting (Forward next); dependents })
    then add_dependent next (Then cell)
    else forward cell next

(** Does what [dependent] says when [source] has finished. *)
and add_dependent (source : cell) dependent =
  match Atomic.Loc.get [%atomic.loc source.state] with
  | Done _ | Failed _ -> notify dependent
  | Pending { stage; dependents } as old ->
    if
      not
        (Atomic.Loc.compare_and_set [%atomic.loc source.state] old
           (Pending { stage; dependents = dependent :: dependents }))
    then add_dependent source dependent

(** Finishes [cell], unless it has finished already (as a promise that is
    resolved twice has), and starts the tasks that depend on it. *)
and finish (cell : cell) (final : state) =
  match conclude cell final with
  | None -> ()
  | Some dependents ->
    wake_waiters ();
    List.iter notify dependents

(** Puts [cell] in its [final] state, unless it has finished already, and
    returns what is to be done now that it has. *)
and conclude (cell : cell) (final : state) =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done _ | Failed _ -> None
  | Pending { dependents; _ } as old ->
    (* The tasks that depend on [cell] are cancelled with it before any of
       them can be seen to be ready to run. *)
    if Atomic.Loc.get [%atomic.loc cell.canceled]
    then
      List.iter
        (function
          | Then next -> Atomic.Loc.set [%atomic.loc next.canceled] true
          | Wake _ | Forget _ -> ())
        dependents;
    if Atomic.Loc.compare_and_set [%atomic.loc cell.state] old final
    then Some dependents
    else conclude cell final

(* Waiting for tasks *)

(** What each domain that sleeps inside a task waits for. Such a domain is not
    counted as running, so the pool may look quiet while one of them has been
    told that it can go on but has not yet woken up: the end of the program
    ([finalize]) waits for those. *)
type sleeper = { woken : unit -> bool @@ portable }

let sleepers : sleeper list Atomic.t = Atomic.make []

let rec change_sleepers f =
  let old = Atomic.get sleepers in
  if not (Atomic.compare_and_set sleepers old (f old)) then change_sleepers f

(** [f ()], run while the domain is among those that sleep until [woken ()]. *)
let asleep_until (woken : unit -> bool) f =
  let sleeper = { woken } in
  change_sleepers (fun all -> sleeper :: all);
  match f () with
  | result ->
    change_sleepers (List.filter (fun other -> other != sleeper));
    result
  | exception exn ->
    change_sleepers (List.filter (fun other -> other != sleeper));
    raise exn

(** Whether a domain that sleeps inside a task is about to go on. *)
let sleeper_woken () =
  List.exists (fun sleeper -> sleeper.woken ()) (Atomic.get sleepers)

(** A worker is about to sleep inside a task that does not run in a fiber: the
    pool may run another task in its place, on a new worker if need be. Lean
    makes a thread for that without limit. Here, when there are no more
    domains to be had, the worker is given something to run in a fiber
    instead of sleeping, and is not counted as blocked. *)
let worker_blocks () =
  let action =
    update (fun s ->
        let blocked = { s with blocked = s.blocked + 1 } in
        if s.queued = 0
        then blocked, `Sleep
        else if s.idle > 0
        then blocked, `Wake
        else if s.workers < s.worker_limit
        then { blocked with workers = s.workers + 1; idle = s.idle + 1 }, `Spawn
        else if needs_help blocked
        then
          match pop_first s.queues with
          | Some (item, queues) ->
            { s with queues; queued = s.queued - 1 }, `Run item
          | None -> blocked, `Sleep
        else blocked, `Sleep)
  in
  match action with
  | `Run item -> Some item
  | `Wake ->
    wake_worker ();
    settled ();
    None
  | `Spawn ->
    spawn_worker ();
    settled ();
    None
  | `Sleep ->
    settled ();
    None

let worker_resumes () = update (fun s -> { s with blocked = s.blocked - 1 }, ())

(** Sleeps for [wait] at most, until [woken ()]. If the time is up, which a
    promise dropped meanwhile may be why, collects unless another domain has
    just done so. Returns how long to sleep for next time. *)
let sleep_or_collect ~wait woken =
  let start = now () in
  sleep_until ~nanos:wait woken;
  if now () - start >= wait
  then (
    ignore (collect_for_promises () : bool);
    next_wait wait)
  else wait

(** [drain_dropped ()], unless what runs here holds a reference or a thunk
    ([Lean_ref.held]), which a callback could wait for forever: an idle
    worker, a wait that holds nothing, or the end of the program does it
    then. *)
let drain_if_free () = if Lean_ref.held () = 0 then drain_dropped ()

(** Whether there are dropped promises that a wait here is to resolve. *)
let drainable () = Lean_ref.held () = 0 && has_dropped ()

(** A worker sleeps, inside a task, until [finished ()]. What it runs meanwhile
    leaves its stack on finishing or on waiting, whichever comes first. *)
let rec worker_waits ~wait (finished : unit -> bool) =
  drain_if_free ();
  if not (finished ())
  then
    match worker_blocks () with
    | Some item ->
      run_item item ~fiber:true;
      worker_waits ~wait finished
    | None ->
      let wait =
        sleep_or_collect ~wait (fun () ->
            finished () || needs_help (Atomic.get scheduler) || drainable ())
      in
      worker_resumes ();
      worker_waits ~wait finished

(** A worker spins, inside a task that it cannot leave, until [ready ()]:
    [Lean_ref] waits so for a reference or a thunk that another task holds,
    with no way to be told when it is given up. Meanwhile the pool runs other
    tasks, the one that holds it perhaps, as it does in [worker_waits]. *)
let rec worker_spins ready =
  if not (ready ())
  then
    match worker_blocks () with
    | Some item ->
      run_item item ~fiber:true;
      worker_spins ready
    | None ->
      while not (ready () || needs_help (Atomic.get scheduler)) do
        Unix.sleepf 0.000_05
      done;
      worker_resumes ();
      worker_spins ready

let () =
  Lean_ref.set_spinner (fun ready ->
      if Atomic.Loc.get [%atomic.loc (context ()).in_pool]
      then
        (* [ready] cannot be called from another domain, so the end of the
           program waits for this task to go on, as it does in Lean, whose
           workers spin there. *)
        asleep_until (fun () -> true) (fun () -> worker_spins ready)
      else
        while not (ready ()) do
          Unix.sleepf 0.000_05
        done)

(** A domain that is not of the pool waits for [finished ()]. If the pool is
    quiet, only another such domain can still finish a task, or the dropping of
    a promise, which a collection finds: one is run at once, if one is due
    ([collect_for_promises]). Otherwise, one is run now and then, as in
    [worker_waits]. *)
let rec outside_waits ~wait finished =
  drain_if_free ();
  if not (finished ())
  then (
    let epoch = Atomic.get quiet_epoch in
    if quiet (Atomic.get scheduler)
       && (Atomic.get main_asleep || Domain.is_main_domain ())
       && collect_for_promises ()
    then drain_if_free ();
    if not (finished ())
    then
      let wait =
        sleep_or_collect ~wait (fun () ->
            finished ()
            || (not (Int.equal (Atomic.get quiet_epoch) epoch))
            || drainable ())
      in
      outside_waits ~wait finished)

(** The domain sleeps until [finished ()]. A task with a domain of its own is
    not running meanwhile: the pool may be quiet while it sleeps, as it may
    while the workers do. *)
let sleeps finished =
  asleep_until finished @@ fun () ->
  let context = context () in
  if Atomic.Loc.get [%atomic.loc context.in_pool]
  then worker_waits ~wait:first_wait finished
  else
    let dedicated = Atomic.Loc.get [%atomic.loc context.dedicated] in
    let main = Domain.is_main_domain () in
    Atomic.incr outside_waiting;
    if dedicated then count_dedicated (-1);
    if main then Atomic.set main_asleep true;
    if dedicated || main then settled ();
    outside_waits ~wait:first_wait finished;
    if main then Atomic.set main_asleep false;
    if dedicated then count_dedicated 1;
    Atomic.decr outside_waiting

(** Waits until one of [cells] has finished. Without a pool only the dropping
    of a promise can make one finish. A task in a fiber is suspended, unless
    what waits was called from C, which no effect can cross: the domain sleeps
    then, as it does for a task that runs on its stack. *)
let rec wait_for (cells : cell list) =
  let finished () = List.exists finished cells in
  drain_if_free ();
  if not (finished ())
  then
    if serial ()
    then (
      collect ();
      drain_if_free ();
      if not (finished ())
      then
        failwith
          "Lean runtime: waiting for a task that can never finish: there is \
           no pool of workers to run it (the task manager is not started, \
           LEAN_NUM_THREADS is 0, or domains cannot be made), and no \
           promise that it waits for has been dropped")
    else if Atomic.Loc.get [%atomic.loc (context ()).in_fiber]
    then (
      match perform (Suspend cells) with
      | () -> wait_for cells
      | exception Effect.Unhandled (Suspend _) -> sleeps finished)
    else sleeps finished

(** Whether the task being run is synchronous. *)
let in_synchronous_task () =
  match Atomic.Loc.get [%atomic.loc (context ()).current] with
  | Some cell -> cell.priority = synchronous
  | None -> false

(** Whether [cell], which can run, may be run by a domain that waits for it. A
    synchronous task is left to whatever finishes the task that it depends on,
    which starts such tasks in turn, as Lean does. Only another synchronous task
    runs it, which may be running in that very turn: Lean panics then. *)
let may_run_here (cell : cell) =
  cell.priority <> synchronous || in_synchronous_task ()

(** Waits for [cell] to finish, running it here if nothing has started it. *)
let rec wait cell =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done _ | Failed _ -> ()
  | Pending { stage = Waiting job; _ } when ready job && may_run_here cell ->
    run cell;
    wait cell
  | Pending { stage = Waiting _ | Running | Promised; _ } -> wait_for [cell]

let get (cell : 'a t) : 'a =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done value -> Obj.obj (Lean_share.get value)
  | Failed _ | Pending _ ->
    wait cell;
    Obj.obj (result cell)

(** [task], which Lean code supplied, safe to use from the pool. *)
let shared (task : 'a t) : cell =
  Lean_share.share_value (Obj.repr task);
  task

let spawn_job job ~priority : cell =
  let cell = new_cell (Waiting job) ~priority in
  start (Start cell);
  cell

let failed_here exn : cell =
  { mark = Lean_mark.task_local;
    state = Failed (Lean_share.local (Obj.repr exn));
    canceled = false;
    priority = 0
  }

(** The task of [f ()], run here and now. As for a task of the pool, an
    exception is reported and kept for whoever gets the value. *)
let[@inline] now ~what ~priority (f : unit -> cell) : cell =
  match f () with
  | cell -> cell
  | exception exn ->
    report_failure exn ~what ~priority;
    failed_here exn

(** A priority that a client gives, as [priority_of_nat] makes it: one that is
    too high gets a domain of its own, and one that is negative, which Lean's
    [Task.Priority] cannot be, the lowest priority of the queues. *)
let checked priority =
  if priority > max_priority then dedicated else Int.max 0 priority

let spawn (f : unit -> 'a) ~priority : 'a t =
  let priority = checked priority in
  if serial ()
  then now ~what:"Task.spawn" ~priority (fun () -> pure (Obj.repr (f ())))
  else spawn_job (Run (Lean_share.share (Obj.repr f))) ~priority

(** A task for [job], which uses the value of [source]. With [sync], it runs
    where [source] finishes. *)
let after (source : cell) job ~priority ~sync : cell =
  let priority = if sync then synchronous else checked priority in
  let cell = new_cell (Waiting job) ~priority in
  add_dependent source (Then cell);
  cell

let[@inline] immediate source ~sync = (sync || serial ()) && finished source

let map_job f source ~io ~priority ~sync =
  let source = shared source in
  after source (Map { f = Lean_share.share f; source; io }) ~priority ~sync

let bind_job f source ~io ~priority ~sync =
  let source = shared source in
  after source (Bind { f = Lean_share.share f; source; io }) ~priority ~sync

(** The task of [f] applied to the value of [source], which has finished, run
    here and now. The failure of [source] has been reported. *)
let[@inline] now_after ~what ~priority ~sync (source : 'a t) (f : 'a -> cell)
    : cell =
  let priority = if sync then synchronous else checked priority in
  match get source with
  | exception exn -> failed_here exn
  | value -> now ~what ~priority (fun () -> f value)

let map (f : 'a -> 'b) (source : 'a t) ~priority ~sync : 'b t =
  if immediate source ~sync
  then
    now_after ~what:"Task.map" ~priority ~sync source (fun value ->
        pure (Obj.repr (f value)))
  else map_job (Obj.repr f) source ~io:false ~priority ~sync

let bind (source : 'a t) (f : 'a -> 'b t) ~priority ~sync : 'b t =
  if immediate source ~sync
  then now_after ~what:"Task.bind" ~priority ~sync source f
  else bind_job (Obj.repr f) source ~io:false ~priority ~sync

(** The same for functions that return [BaseIO] actions. *)
let map_io (f : 'a -> unit -> 'b) (source : 'a t) ~priority ~sync : 'b t =
  if immediate source ~sync
  then
    now_after ~what:"IO.mapTask" ~priority ~sync source (fun value ->
        pure (Obj.repr (f value ())))
  else map_job (Obj.repr f) source ~io:true ~priority ~sync

let bind_io (source : 'a t) (f : 'a -> unit -> 'b t) ~priority ~sync : 'b t =
  if immediate source ~sync
  then
    now_after ~what:"IO.bindTask" ~priority ~sync source (fun value ->
        f value ())
  else bind_job (Obj.repr f) source ~io:true ~priority ~sync

(** The value of the first of [tasks] that has finished, waiting for one if need
    be. *)
let wait_any (tasks : 'a t list) : 'a =
  let first () = List.find_opt finished tasks in
  if Option.is_none (first ()) && not (List.is_empty tasks)
  then wait_for tasks;
  match first () with
  | Some cell -> Obj.obj (result cell)
  | None -> failwith "IO.waitAny: expected a nonempty list of tasks, got []"

let cancel (cell : 'a t) =
  if not (finished cell) then Atomic.Loc.set [%atomic.loc cell.canceled] true

(** Whether the task being run has been cancelled. *)
let check_canceled () =
  match Atomic.Loc.get [%atomic.loc (context ()).current] with
  | None -> false
  | Some cell ->
    Atomic.Loc.get [%atomic.loc cell.canceled]
    || (Atomic.get scheduler).shutting_down

(** [IO.TaskState]: waiting, running or finished. Nothing is resolved here,
    as Lean code may hold a lock of the runtime (see [finalize]). *)
let state (cell : 'a t) =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Pending { stage = Waiting _; _ } -> 0
  | Pending { stage = Running | Promised; _ } -> 1
  | Done _ | Failed _ -> 2

(* Promises. Lean resolves a promise that is dropped to [none] when its
   reference count reaches zero. Here that happens after a collection has found
   that the promise is unreachable, which is later: the collections that the
   program makes anyway, or one that a domain makes because it has waited for
   a task for a while ([sleep_or_collect], [work]), or at the end of the
   program ([finalize]). *)

type 'a promise = { task : cell }

(* The promise is kept until it has been resolved: all that the caller needs
   of it otherwise is its task, which does not keep the promise from being
   collected, and so from being taken for dropped, before this. *)
let resolve_option (promise : 'a promise) (value : 'a option) =
  finish promise.task (Done (Lean_share.share (Obj.repr value)));
  ignore (Sys.opaque_identity promise : 'a promise)

(* The finaliser does not take the promise, so that the weak pointer of
   [promises] is emptied by the collection that finds the promise
   unreachable. Like [promises], it only reaches the task through the
   registration, which lets go of it when the promise is resolved: what a
   resolved promise holds can be collected as soon as the promise is. *)
let new_promise () : 'a promise =
  let task = new_cell Promised ~priority:0 in
  (* Not [Some task] as it stands: the promise is a block of the same shape,
     which the compiler may then take for the same block, which the
     registration would keep alive. *)
  let registration = { pending = Some (Sys.opaque_identity task) } in
  Atomic.incr unresolved;
  add_dependent task (Forget registration);
  let promise = { task } in
  Gc.finalise_last
    (fun () ->
      match Atomic.Loc.get [%atomic.loc registration.pending] with
      | Some task -> drop task
      | None -> ())
    promise;
  register (Obj.repr promise) registration;
  promise

let resolve (promise : 'a promise) (value : 'a) =
  resolve_option promise (Some value)

(* Not inlined, so that the caller keeps the promise until here: the field
   could otherwise be read earlier, and the promise taken for dropped while
   the program still has it. *)
let[@inline never] promise_result (promise : 'a promise) : 'a option t =
  promise.task

(* The end of the program. Lean's [lean_finalize_task_manager] lets the workers
   finish everything that is queued or running, tasks that nothing waits for
   included, while [IO.checkCanceled] is true. A worker that sleeps for
   something that can no longer happen is abandoned (Lean would not exit).
   [IO.Process.exit] and an internal panic do not wait, as in Lean (see
   [Lean_exit.wait_for_tasks_at_exit]).

   Lean also resolves a promise to [none] as soon as it is dropped, which may
   let tasks go on, or run callbacks where it is dropped, even if no task was
   ever started. Here a collection finds the promises that have been dropped,
   so the end of the program goes by this rule. First it collects, resolves
   what that found, and only then runs here what is queued, which may block
   this domain, as a task that reads its input does. Work in progress is a task
   that is queued, a worker that runs a task, a task with a domain of its own
   that runs, a domain that sleeps inside a task and has been told to go on,
   and a domain that resolves dropped promises ([draining]), which includes
   the callbacks that it runs. While there is work in progress, this waits,
   and collects after a hundredth of a second, then twice as long each time
   up to a second, as a task that waits does: a task may only stop once a
   promise has been dropped. Once there is none, it collects, resolves what
   that found, and waits again for whatever that let go on. It only collects
   while some promise has not been resolved: otherwise there is none to find.
   The program ends when no dropped promise has been resolved, by any domain,
   since the count was read before the first of those waits. None of this is
   done when the program does not wait for its tasks, or when another domain
   is ending the process ([Lean_exit.wait_for_tasks_at_exit]).

   The promises that have been dropped are only resolved, and so the callbacks
   on them only run, in a domain that waits for a task ([wait_for],
   [worker_waits], [outside_waits]) while what runs there holds no reference
   or thunk ([Lean_ref.held], [drain_if_free]), in an idle worker ([work]),
   or here: never where Lean code may hold a lock of the runtime (a reference
   being modified, a thunk being forced, a handle that it has locked), such
   as [state] or the sleeps of [Lean_io], where a callback could wait for
   that lock forever. A collection made anywhere else only finds them. *)

let finalize () =
  let s = Atomic.get scheduler in
  let started =
    s.workers > 0
    || s.dedicated_running > 0
    || s.queued > 0
    || (not (List.is_empty (Atomic.get sleepers)))
    || Atomic.get unresolved > 0
  in
  let in_task =
    Option.is_some (Atomic.Loc.get [%atomic.loc (context ()).current])
  in
  if started && (not in_task) && Lean_exit.wait_for_tasks_at_exit ()
  then (
    update (fun s -> { s with shutting_down = true }, ());
    if Domain.is_main_domain ()
    then (
      Atomic.set main_asleep true;
      Atomic.incr quiet_epoch;
      wake_waiters ());
    (* What is queued may block this domain, which would then never collect:
       the dropped promises are found and resolved first. *)
    let collect_promises () =
      if Atomic.get unresolved > 0
      then (
        collect ();
        drain_dropped ())
    in
    collect_promises ();
    run_queued ();
    Atomic.set promise_wait first_wait;
    let quiet_now () =
      quiet (Atomic.get scheduler)
      && (not (sleeper_woken ()))
      && Atomic.get draining = 0
    in
    let rec wait_until_quiet ~wait =
      if not (quiet_now ())
      then (
        let wait = sleep_or_collect ~wait quiet_now in
        drain_dropped ();
        wait_until_quiet ~wait)
    in
    let rec settle resolved =
      wait_until_quiet ~wait:first_wait;
      collect_promises ();
      wait_until_quiet ~wait:first_wait;
      let now_resolved = Atomic.get dropped_resolved in
      if now_resolved <> resolved then settle now_resolved
    in
    settle (Atomic.get dropped_resolved))

let () = Domain.Safe.at_exit finalize
