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
    of Lean's runtime runs them.

    A task is a [cell]. Its [state] is [Pending] until it becomes [Done] or
    [Failed]. That happens once ([finish]), and starts the tasks that depend on
    it. A pending task is waiting for its turn or for the task that it depends
    on, is running, or is a promise not yet resolved. The state of the scheduler
    is a single immutable record, which [update] replaces. Mutexes and condition
    variables are only used for sleeping.

    A domain that waits for a task ([Task.get]) runs the task if nothing has
    started it, unless the task is synchronous or dedicated ([may_run_here]).
    Otherwise, a waiting task that runs in a fiber is removed from its worker.
    The wait performs [Suspend], the worker continues with other tasks, and any
    worker resumes the suspended task once one of the tasks that it waits for
    has finished. A task may therefore move from one domain to another at each
    wait, and the parts of [context] that belong to it move with it. A task that
    runs on the stack of its worker sleeps there instead.

    The type checker checks this file for data races, with two exceptions. The
    first is where a mode crossing is justified in a comment ([fiber],
    [start_fiber]). The second is the Lean values that the tasks carry, which
    have type [Lean_share.t]. The reasons why those may be passed to another
    domain are given in [Lean_share]. *)

[@@@alert "-unstable"]

type value = Lean_share.t

(** The continuation of a waiting task. It is resumed only once, by the worker
    that takes it from a queue. The stack of a task can only reach what the task
    could reach while it ran, and the worker that the task leaves keeps no
    reference to it. These facts, which the type checker does not know, are what
    make the mode crossing sound. *)
type fiber : value mod portable contended =
  { continuation : (unit, unit) Effect.Deep.continuation }
[@@unsafe_allow_any_mode_crossing]

(** The standard streams that the running task has redirected (see [Lean_io]).
    They are used by one domain at a time, namely the domain that runs the task.
    That domain passes them to the synchronous tasks that it runs on its own
    stack, and takes them back afterwards. Without a pool, it does the same for
    every task that it runs. A new task of the pool starts without any ([slice],
    [without_streams]). Each stream is therefore a [Lean_share.t] that only one
    domain at a time can reach. *)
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
      }  (** As [Map], where [f] returns a task to wait for. *)
  | Forward of cell  (** The value of a task that has finished. *)

and stage =
  | Waiting of job
      (** Queued, or waiting for the task that it depends on to finish. *)
  | Running
  | Promised  (** Finished by resolving a promise. *)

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
      (** The task of a promise. Remove the task from its entry in [promises],
          so that [promises] does not keep its value alive. *)

(** Something for the pool to run. *)
and item =
  | Start of cell
  | Resume of suspended

(** A waiting task that is not on the stack of any worker. *)
and suspended =
  { fiber : fiber;
    rank : int;  (** The priority of the task. *)
    current : cell option;
    streams : streams;
    held : int  (** Its [Lean_ref.held] count. *)
  }

(** A task that waits for one of several tasks to finish. The waiter is
    registered with each of them. *)
and waiter =
  { mutable waiting : (suspended * cell list) option [@atomic]
        (** The task and the tasks that it waits for. The first of those to
            finish takes this value and resumes the task, so that the others,
            which may survive longer, no longer reference the task. *)
  }

(** The entry of a promise in the list of promises that may be dropped
    ([promises]). It refers to the task of the promise until that task has
    finished. *)
and registration = { mutable pending : cell option [@atomic] }

and cell =
  { mutable mark : Lean_mark.t; [@atomic] [@warning "-unused-field"]
        (** The first field, where [Lean_share] expects the mark. Only the tasks
            created by [pure] and [failed_here] are ever unshared. Nothing in
            this module reads it. *)
    mutable state : state; [@atomic]
    mutable canceled : bool; [@atomic]
    priority : int
  }

type 'a t = cell

(* Priorities, as in Lean. [0] to [max_priority] select the queues of the pool,
   [dedicated] gives a task a dedicated domain, and [synchronous] tasks run in
   the domain where the task that they depend on finishes. *)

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
        (** Workers asleep inside a task that could not be suspended. *)
    dedicated_domains : int;  (** The domains created for dedicated tasks. *)
    dedicated_running : int;
        (** Those whose task is not asleep in [wait_for]. *)
    delayed : queue;
        (** Dedicated tasks that the first of those domains to finish its task
            will run. *)
    worker_limit : int;
        (** The pool creates no more domains than this. The limit is lowered
            when a domain cannot be created, and restored later
            ([allow_spawns]). *)
    shutting_down : bool
  }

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

(** The value of [LEAN_NUM_THREADS], which Lean reads with C's [atoi] and
    converts to an unsigned 32-bit number. White space and a sign may precede
    the digits. The digits end at the first other character, and the number is 0
    if there are none. A number outside the range of C's [long] is replaced by
    the nearest number in that range. A negative number is therefore usually
    read as a very large number of workers. *)
let workers_of_string string =
  let length = String.length string in
  let rec skip i =
    if
      i < length
      && (Char.equal string.[i] ' '
         || (string.[i] >= '\t' && string.[i] <= '\r'))
    then skip (i + 1)
    else i
  in
  let start = skip 0 in
  let negative = start < length && Char.equal string.[start] '-' in
  let signed = negative || (start < length && Char.equal string.[start] '+') in
  (* [n] is the negation of the number read so far, since the range of [long]
     extends further below zero than above it. *)
  let rec digits i n =
    if i < length && string.[i] >= '0' && string.[i] <= '9'
    then
      let digit = Int64.of_int (Char.code string.[i] - Char.code '0') in
      let fits =
        Int64.compare n (Int64.div (Int64.add Int64.min_int digit) 10L) >= 0
      in
      digits (i + 1)
        (if fits then Int64.sub (Int64.mul n 10L) digit else Int64.min_int)
    else n
  in
  let n = digits (if signed then start + 1 else start) 0L in
  let n =
    if negative
    then n
    else if Int64.equal n Int64.min_int
    then Int64.max_int
    else Int64.neg n
  in
  Int64.to_int (Int64.logand n 0xFFFF_FFFFL)

(** The number of workers that may run tasks at once. This is [LEAN_NUM_THREADS]
    if it is set, and otherwise one fewer than the number of processors, which
    leaves one for the main domain. *)
let max_workers =
  match Sys.getenv_opt "LEAN_NUM_THREADS" with
  | Some string -> workers_of_string string
  | None ->
    max 1 ((Domain.recommended_domain_count [@alert "-use_multicore"]) () - 1)

(** The number of domains that the program may have, including the main domain.
    OxCaml allows 128 by default. *)
let max_domains = Domain.max_domain_count [@alert "-use_multicore"]

(** The pool never has more workers than this. With the default number of
    domains, this leaves some for tasks with dedicated domains. *)
let hard_worker_limit = Int.min 96 (max_domains - 1)

(** The number of dedicated tasks that may have domains at the same time. The
    other domains are left for the pool: [max_workers] of them, or eight if
    [max_workers] is larger. Dedicated tasks therefore cannot take every domain.
    One dedicated task may have a domain whenever that leaves a domain for the
    pool. *)
let dedicated_limit =
  let reserved = Int.min max_workers 8 in
  Int.max (Int.min 1 (max_domains - 2)) (max_domains - 1 - reserved)

let no_tasks = { front = []; back = [] }

let scheduler =
  Atomic.make
    { queues = List.init (max_priority + 1) (fun _ -> no_tasks);
      queued = 0;
      workers = 0;
      idle = 0;
      blocked = 0;
      dedicated_domains = 0;
      dedicated_running = 0;
      delayed = no_tasks;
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

(** Whether the program has asked for tasks to run in parallel. Lean programs
    call [lean_init_task_manager] once their modules have been initialised.
    Until then, in Lean as here, a task runs where it is created. This is what
    makes it sound to share the constants of the modules as they are
    initialised, since no other domain exists yet. *)
let started = Atomic.make false

(** Whether the tasks of the pool run in fibers. *)
let fibers = Atomic.make false

(** The size of the stack of a fiber is fixed when the program starts, by the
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

(** Whether there is no pool, because none was requested or because the runtime
    allows only one domain (as it does unless OxCaml is configured with
    [--enable-multidomain]). Tasks then run where they are started, as soon as
    they can. *)
let[@inline] serial () =
  (not (Atomic.get started)) || max_workers = 0 || max_domains = 1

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

(** If [first], [item] is put before the items already queued with the same
    priority. *)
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

(* Sleeping. Workers with nothing to run sleep in [pool]. Domains waiting for a
   task to finish, or for the pool to become quiet, sleep in [done_]. Each is a
   mutex and a condition variable whose wait can time out (see [lean_spawn.c]).
   A state is always changed first. The domains that may be waiting for the
   change are then woken with the mutex held. Those domains check, with the
   mutex held, that they have not been woken before they sleep. A worker checks
   the state of the scheduler. A domain that sleeps in [done_] waits for an
   arbitrary condition, so it checks a count of the wakes instead ([wakes]).

   No code that polls runs while a mutex is held. A signal handler or a
   finaliser of the host, which runs at a poll, may raise an exception, which
   would leave the mutex locked. It may also finish a task, which wakes the
   domains asleep in [done_] and so needs the mutex. *)

type sleep_place = int

let pool : sleep_place = 0

let done_ : sleep_place = 1

external sleep_lock : sleep_place -> unit @@ portable = "lean_sleep_lock"

external sleep_unlock : sleep_place -> unit @@ portable
  = "lean_sleep_unlock"

(** Waits, with the mutex held, until woken or until [nanos] nanoseconds have
    passed. A negative [nanos] means no time limit. *)
external sleep_wait : sleep_place -> int -> unit @@ portable
  = "lean_sleep_wait"

external sleep_signal : sleep_place -> unit @@ portable
  = "lean_sleep_signal"

external sleep_broadcast : sleep_place -> unit @@ portable
  = "lean_sleep_broadcast"

external now_nanos : unit -> (int64[@unboxed]) @@ portable
  = "lean_monotonic_nanos_bytecode" "lean_monotonic_nanos"

(** The time in nanoseconds on a monotonic clock, for computing intervals. *)
let now () = Int64.to_int (now_nanos ())

(** How many domains are, or are about to be, asleep in [done_]. *)
let waiters = Atomic.make 0

(** Counts the times that the domains asleep in [done_] have been woken. A
    domain reads the count before it evaluates the condition that it waits for.
    If the count has changed by the time the domain holds the mutex, the
    condition may have changed too, and the domain does not sleep. *)
let wakes = Atomic.make 0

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
    Atomic.incr wakes;
    sleep_lock done_;
    sleep_broadcast done_;
    sleep_unlock done_)

(** Counts the collections run to find dropped promises. A collection run by
    another domain may leave finalisers for this domain to run at its next poll,
    and those finalisers may change what the domain is waiting for. A domain
    therefore reads the count before it polls, and if the count has changed by
    the time it would sleep, it polls again instead of sleeping. *)
let collections = Atomic.make 0

(** Sleeps in [done_] for at most [nanos] nanoseconds, or until woken if [nanos]
    is negative. Does not sleep if the domains asleep there have been woken
    since [ticket] was read from [wakes], or if a collection has run since
    [seen] was read from [collections]. *)
let sleep_unless_woken ~ticket ~seen nanos =
  sleep_lock done_;
  if
    Int.equal (Atomic.get wakes) ticket
    && Int.equal (Atomic.get collections) seen
  then sleep_wait done_ nanos;
  sleep_unlock done_

(** Sleeps until [finished ()], or for at most [nanos] nanoseconds if given. *)
let sleep_until ?nanos finished =
  let deadline = Option.map (fun nanos -> now () + nanos) nanos in
  Atomic.incr waiters;
  let rec sleep () =
    let seen = Atomic.get collections in
    Sys.poll_actions ();
    let ticket = Atomic.get wakes in
    let finished = finished () in
    (* How long to sleep. 0 means not at all, and -1 means until woken. *)
    let left =
      match deadline with
      | None -> -1
      | Some deadline -> Int.max 0 (deadline - now ())
    in
    if (not finished) && left <> 0 then sleep_unless_woken ~ticket ~seen left;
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
        (** Whether the code running in the domain can be suspended when it
            waits. *)
    mutable in_pool : bool; [@atomic]  (** Whether the domain is a worker. *)
    mutable dedicated : bool; [@atomic]
        (** Whether the domain was created for dedicated tasks. *)
    mutable asleep : bool [@atomic]
        (** Whether the domain, which is not a worker, is counted as asleep in
            [wait_for] ([sleeps]). *)
  }

let no_streams = { input = None; output = None; error = None }

let context_key =
  Domain.Safe.DLS.new_key (fun () ->
      { current = None;
        streams = no_streams;
        in_fiber = false;
        in_pool = false;
        dedicated = false;
        asleep = false
      })

(** Must not be kept across anything that may wait, since the task may continue
    in another domain. *)
let[@inline] context () = Domain.Safe.DLS.get context_key

let streams () = Atomic.Loc.get [%atomic.loc (context ()).streams]

let set_streams streams =
  Atomic.Loc.set [%atomic.loc (context ()).streams] streams

(* Fibers. The standard library does not state that these functions may be used
   from any domain, although they may, since they only touch the stack of the
   calling domain. *)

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

(* A stack overflow is an asynchronous exception, which can only be caught by a
   handler installed by [Sys.with_async_exns]. Such a handler covers the whole
   domain, whichever fiber it is running. Lean aborts the program when the stack
   of any thread overflows, so the body of each domain of the pool is run inside
   such a handler. *)
let with_async_exns : ((unit -> unit) -> unit) @ portable =
  Obj.magic_portable Sys.with_async_exns

let in_domain (body : unit -> unit) () =
  match with_async_exns body with
  | () -> ()
  | exception Stack_overflow -> Lean_exit.stack_overflow ()

(** Runs [body ()] and then [over ()], whether or not [body] raises. An
    asynchronous exception raised by [body], such as [Sys.Break] from a
    finaliser or a signal handler, is raised again here as an ordinary
    exception. A stack overflow ends the program instead, as in [in_domain]. *)
let until_over (body : unit -> unit) ~over =
  match with_async_exns body with
  | () -> over ()
  | exception Stack_overflow -> Lean_exit.stack_overflow ()
  | exception exn ->
    over ();
    raise exn

(* Lean closures *)

(** Applies [f], a Lean closure, to [x]. *)
let[@inline] apply (f : value) (x : Obj.t) : Obj.t =
  (Obj.obj (Lean_share.get f) : Obj.t -> Obj.t) x

(** As [apply], for a closure that returns an [IO] action, which is then run. *)
let[@inline] apply_io (f : value) (x : Obj.t) : Obj.t =
  (Obj.obj (Lean_share.get f) : Obj.t -> unit -> Obj.t) x ()

(* Tasks *)

let new_cell stage ~priority =
  { mark = Lean_mark.task;
    state = Pending { stage; dependents = [] };
    canceled = false;
    priority
  }

let pure (value : 'a) : 'a t =
  { mark = Lean_mark.task;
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
         | Waiting _ -> "is waiting for its turn or for another task"
         | Running -> "is running"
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

(** Reports an exception raised by a task. Lean code does not raise exceptions,
    so the exception came from OxCaml code called by Lean code. [what] names the
    operation that created the task. No exception escapes from this function,
    because a failure to write the report (standard error may be closed) must
    not prevent the task from finishing. A task that runs out of memory ends the
    program, as in Lean. *)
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

(** The exception of the task whose value [job] uses, if that task failed. [job]
    then fails with the same exception, which has already been reported. *)
let source_failure = function
  | Run _ -> None
  | Map { source; _ } | Bind { source; _ } | Forward source -> (
    match Atomic.Loc.get [%atomic.loc source.state] with
    | Failed exn -> Some exn
    | Done _ | Pending _ -> None)

(* Dropped promises. The finaliser of a promise runs wherever its domain happens
   to allocate or poll, possibly with locks held, so it only adds the task of
   the promise to [dropped]. The next domain to reach a point where tasks may be
   finished ([drain_dropped]) resolves the promise. *)

let dropped : cell list Atomic.t = Atomic.make []

let rec drop cell =
  let old = Atomic.get dropped in
  if not (Atomic.compare_and_set dropped old (cell :: old)) then drop cell

let[@inline] has_dropped () =
  match Atomic.get dropped with [] -> false | _ :: _ -> true

(** The number of dropped promises that have been resolved to [none], and the
    number of domains currently resolving some ([drain_dropped]). A promise is
    counted only once the tasks that its resolution allows to continue can be
    seen to be running or queued. [finalize] relies on this. *)
let dropped_resolved = Atomic.make 0

let draining = Atomic.make 0

(** The number of workers among the domains counted by [draining]. In Lean, the
    callbacks on a dropped promise run in the thread that drops it, and so
    occupy no worker of the pool. A worker that runs them is therefore not
    counted against [max_workers]. A task that a callback starts and then polls
    for can thus run, even if the pool has a single worker. *)
let resolving = Atomic.make 0

(** Whether as many workers are running tasks as may do so at once. *)
let[@inline] at_capacity s = running s - Atomic.get resolving >= max_workers

(** How many promises have not been resolved. *)
let unresolved = Atomic.make 0

(* The promises that may not have been resolved yet, each with a weak pointer to
   it. The finaliser of a promise is run by the domain that created it, at its
   next poll, which may be a long time away for a sleeping domain. However, once
   a collection has found a promise unreachable, any domain can see that its
   weak pointer is empty ([collect]). A resolved promise releases its task
   immediately, so that the value of the task is not kept alive, and is removed
   from the list later. *)
type registered : value mod portable contended =
  { promise : Obj.t Weak.t;
    registration : registration
  }
[@@unsafe_allow_any_mode_crossing
  "The weak pointer is set before the entry is published, and only checked
   afterwards, which any domain may do."]

let promises : registered list Atomic.t = Atomic.make []

(** The number of promises in [promises], and the number that it contained when
    it was last swept. *)
let registered = Atomic.make 0

let swept = Atomic.make 0

(** Removes the resolved promises from [promises], and moves those that have
    been found unreachable to [dropped]. Returns the number of unreachable
    promises found. *)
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
  (* The promises registered during the sweep are added to the kept ones, rather
     than the other way round, because only the former are copied. *)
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

(** The longest time, in nanoseconds, for which a domain waiting for something
    that only a collection can bring about goes without a collection. The
    interval starts at a hundredth of a second and is doubled each time. *)
let longest_wait = 1_000_000_000

let first_wait = 10_000_000

let next_wait wait = Int.min longest_wait (2 * wait)

(** When the last collection ended and how long it took, in nanoseconds. The
    duration is the elapsed time or, if it is longer, the processor time used by
    the program during the collection, as it is when many domains take part in
    the collection. *)
let last_collection = Atomic.make (0, 0)

(** The number of collections running. A collection that is due only to the
    passage of time ([collect_after]) starts only when no other is running, and
    claims this counter. *)
let collecting = Atomic.make 0

(** How long after the last collection the next collection for dropped promises
    is due ([collect_for_promises]), for the whole program. *)
let promise_wait = Atomic.make first_wait

(** Runs a collection that [collecting] already counts, and removes it from the
    count when it is over, even if a finaliser raises an exception during the
    collection ([until_over]). *)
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

(** Runs a full collection. Afterwards, the promises that it found unreachable
    are in [dropped], and the handles of [Lean_io] that it found unreachable are
    closed, or will be closed when the domains that created them poll. Those
    domains are woken so that they do so. *)
let collect () =
  Atomic.incr collecting;
  collect_claimed ()

(** Calls [collect ()] if no collection is running and if, since the last
    collection ended, at least [wait] nanoseconds and ten times its duration
    have passed. These collections therefore take at most about a tenth of the
    time, and of one processor. Returns whether a collection was run. *)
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

(** [collect_after], at most once every hundredth of a second. *)
let collect_if_due () = collect_after ~wait:first_wait

(** [collect_after], for a domain waiting for something that only a dropped
    promise can bring about. The interval is a hundredth of a second at first,
    and is doubled each time up to a second, for the whole program, until a
    collection finds a dropped promise. Every wait goes through this function. A
    program with no unresolved promise has none to find, and never collects
    here. *)
let collect_for_promises () =
  let wait = Atomic.get promise_wait in
  if Atomic.get unresolved > 0 && collect_after ~wait
  then (
    ignore
      (Atomic.compare_and_set promise_wait wait (next_wait wait) : bool);
    true)
  else false

(** How many tasks are suspended in [wait_for], and so are not on any domain. *)
let suspended_tasks = Atomic.make 0

(** How many domains outside the pool are sleeping in [wait_for]. *)
let outside_waiting = Atomic.make 0

(** Incremented when the pool may have become quiet while such a domain is
    asleep. *)
let quiet_epoch = Atomic.make 0

(** Whether the main domain is sleeping in [wait_for] or waiting for the tasks
    at the end of the program. In either case it does not resolve a promise
    while it waits. *)
let main_asleep = Atomic.make false

(** Whether nothing that could finish a task is running or about to run.
    Sleeping tasks with dedicated domains are not counted. *)
let quiet s = s.queued = 0 && running s = 0 && s.dedicated_running = 0

(** To be called by any domain that may have made the pool quiet. Domains
    waiting for the pool to become quiet, or for a task that now only a dropped
    promise can finish, are notified. *)
let settled () =
  let s = Atomic.get scheduler in
  let outside = Atomic.get outside_waiting > 0 in
  if quiet s && outside then Atomic.incr quiet_epoch;
  if s.shutting_down || (quiet s && outside) then wake_waiters ()

(** Whether something is queued that only a worker sleeping inside a task can
    run, because no more domains can be created and every worker is asleep. *)
let needs_help s =
  s.queued > 0 && s.idle = 0 && s.workers >= s.worker_limit && running s = 0

(** Runs [f], which starts or resumes a fiber. If [resumed] is a suspended task,
    the state that belongs to it replaces that of this domain while [f] runs.
    For a new task, [f] runs with no redirected streams. *)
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

(** Runs [f ()] without the redirected streams of the caller, since a new task
    starts with none, even when it runs on the stack of a task that waits for
    it. The streams are then restored for the code running at that point, which
    may be in another domain. *)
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

(** As [without_streams], for starting [cell] on the stack of this domain. As in
    Lean, a synchronous task runs with the streams of the code that finishes the
    task that it depends on. Without a pool, a task runs with the streams of the
    code that starts it. *)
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
      try Lean_exit.prerr_line ("Lean runtime: " ^ what ^ ": " ^ message)
      with _ -> ()
    in
    match exn with
    | Out_of_memory -> Lean_exit.internal_panic "out of memory"
    | Sys_error _ when String.starts_with ~prefix:"failed to create" message ->
      report "could not create a thread for tasks";
      Lean_exit.abort ()
    | _ ->
      let capacity =
        String.equal message "failed to allocate domain"
        || String.equal message "domain creation not allowed during shutdown"
      in
      if (not capacity) && not (Atomic.exchange reported true)
      then report "could not create a domain for tasks"

(** When the pool last failed to create a domain, on the clock of [now]. *)
let last_failed_spawn = Atomic.make 0

(** Restores the limit on the number of workers, which a failure to create a
    domain lowers, once a hundredth of a second has passed since the failure.
    The pool then tries again to create a domain when it needs one. A domain
    becomes available when a dedicated task finishes, for example. *)
let allow_spawns () =
  if
    (Atomic.get scheduler).worker_limit < hard_worker_limit
    && now () - Atomic.get last_failed_spawn >= first_wait
  then update (fun s -> { s with worker_limit = hard_worker_limit }, ())

(** The state of the scheduler once a domain created for dedicated tasks has
    ended, or could not be created. *)
let dedicated_ended s =
  { s with
    dedicated_domains = s.dedicated_domains - 1;
    dedicated_running = s.dedicated_running - 1
  }

(** Starts [item] by queueing it with its priority (waking or creating a worker
    for it), by giving it a dedicated domain, or by running it immediately in
    the calling domain. *)
let rec start item =
  match item with
  | Start cell ->
    if cell.priority = synchronous || serial ()
    then run cell
    else if cell.priority = dedicated
    then start_dedicated cell
    else enqueue item ~first:false
  | Resume _ -> enqueue item ~first:true

(** Resumes the task of [waiter] if it is still waiting. *)
and wake waiter =
  match Atomic.Loc.exchange [%atomic.loc waiter.waiting] None with
  | None -> ()
  | Some (suspended, sources) ->
    Atomic.decr suspended_tasks;
    List.iter (fun source -> unlink source waiter) sources;
    start (Resume suspended)

(** Removes [waiter] from the dependents of [source]. *)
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
  allow_spawns ();
  let action =
    update (fun s ->
        if s.worker_limit = 0
        then s, `Run
        else
          let s = enqueued s item ~first in
          if s.idle >= s.queued
          then s, `Wake
          else if
            s.workers - s.blocked - Atomic.get resolving < max_workers
            && s.workers < s.worker_limit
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
  | exception ((Failure _ | Sys_error _ | Out_of_memory) as exn) ->
    spawn_failed exn;
    (* No domain can be created at present, so the pool is limited to the
       workers that it has until [allow_spawns] lets it try again. If the pool
       has no domain at all, the queued items are run in the calling domain. *)
    Atomic.set last_failed_spawn (now ());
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

(** Creates a domain for [cell], unless as many dedicated tasks as are allowed
    already have one. In that case [cell] is delayed: the first of those domains
    to finish its task runs [cell] next. A dedicated task therefore never
    occupies a worker, unless there is no dedicated domain at all. *)
and start_dedicated (cell : cell) =
  let action =
    update (fun s ->
        if s.dedicated_domains < dedicated_limit
        then
          ( { s with
              dedicated_domains = s.dedicated_domains + 1;
              dedicated_running = s.dedicated_running + 1
            },
            `Spawn )
        else if s.dedicated_domains > 0
        then
          { s with delayed = push s.delayed (Start cell) ~first:false }, `Delay
        else s, `Queue)
  in
  match action with
  | `Delay -> ()
  | `Queue -> enqueue (Start cell) ~first:false
  | `Spawn -> (
    let body () =
      adopt_minor_heap ();
      Atomic.Loc.set [%atomic.loc (context ()).dedicated] true;
      run_dedicated (Start cell)
    in
    match (Domain.Safe.spawn [@alert "-use_multicore"]) (in_domain body) with
    | (_ : unit Domain.t) -> ()
    | exception ((Failure _ | Sys_error _ | Out_of_memory) as exn) ->
      spawn_failed exn;
      (* As no domain could be created for it, the task is delayed. If no
         dedicated domain is left to run it, it is queued in the pool with the
         highest priority, together with the tasks that were delayed while its
         domain was being created. *)
      let orphans =
        update (fun s ->
            let s = dedicated_ended s in
            let delayed = push s.delayed (Start cell) ~first:false in
            if s.dedicated_domains > 0
            then { s with delayed }, []
            else
              ( { s with delayed = no_tasks },
                delayed.front @ List.rev delayed.back ))
      in
      settled ();
      List.iter (fun item -> enqueue item ~first:false) orphans)

(** A domain created for dedicated tasks runs [item], then the delayed tasks
    until none is left. *)
and run_dedicated item =
  run_item item ~fiber:false;
  let next =
    update (fun s ->
        match pop s.delayed with
        | Some (item, delayed) -> { s with delayed }, Some item
        | None -> dedicated_ended s, None)
  in
  match next with Some item -> run_dedicated item | None -> settled ()

and worker () =
  adopt_minor_heap ();
  Atomic.Loc.set [%atomic.loc (context ()).in_pool] true;
  work ~wait:first_wait

(** A worker with nothing to run sleeps until there is something to run. While
    tasks are suspended, any of which may be waiting for a promise that only a
    collection can find to be dropped, the worker sleeps for at most [wait]. It
    then collects, unless another domain has just done so, and sleeps for twice
    as long the next time. *)
and work ~wait =
  let seen = Atomic.get collections in
  Sys.poll_actions ();
  if has_dropped ()
  then (
    (* The worker is not idle while it runs the callbacks of dropped promises.
       If it were counted as idle, a task started by a callback would be left to
       this worker, and so would not run until the callback returned. *)
    update (fun s -> { s with idle = s.idle - 1 }, ());
    drain_dropped ();
    update (fun s -> { s with idle = s.idle + 1 }, ());
    settled ());
  let item =
    update (fun s ->
        if s.queued = 0 || at_capacity s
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
    (* The dropped promises are checked last: a finaliser of this domain can
       only add one at a poll, and there is no poll between here and the
       wait. *)
    if
      (s.queued = 0 || at_capacity s)
      && Atomic.get collections = seen
      && not (has_dropped ())
    then sleep_wait pool (if timed then wait else -1);
    sleep_unlock pool;
    if timed && now () - start >= wait
    then (
      ignore (collect_for_promises () : bool);
      work ~wait:(next_wait wait))
    else work ~wait

(** Resolves the dropped promises to [none], as Lean does. All the promises
    taken from [dropped] are resolved before anything that depends on them is
    started. A callback on one of them, which may wait or poll for another,
    therefore never finds that other promise taken by this function but not yet
    resolved. Only called where Lean code holds no lock of the runtime (see
    [finalize]). *)
and drain_dropped () =
  if has_dropped ()
  then (
    Atomic.incr draining;
    let worker = Atomic.Loc.get [%atomic.loc (context ()).in_pool] in
    if worker then Atomic.incr resolving;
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
    if worker then Atomic.decr resolving;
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

(** Runs [item]. If [fiber], a new task is started in its own fiber. *)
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
                { waiting = Some (suspended continuation ~priority, cells) }
              in
              List.iter (fun cell -> add_dependent cell (Wake waiter)) cells;
              (* If one of [cells] had already finished, the task may have been
                 resumed before the waiter was added to all of them. *)
              if Option.is_none (Atomic.Loc.get [%atomic.loc waiter.waiting])
              then List.iter (fun cell -> unlink cell waiter) cells)
        | Lean_ref.Yield ->
          Some
            (fun (continuation : (a, unit) Effect.Deep.continuation) ->
              (* What the task waits for is unknown, so all queued items go
                 first, regardless of their priority. The task being waited for
                 may be one of them, with a lower priority. *)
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

(** Makes [cell] finish in the same way as [next]. *)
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

(** Carries out [dependent] once [source] has finished. *)
and add_dependent (source : cell) dependent =
  match Atomic.Loc.get [%atomic.loc source.state] with
  | Done _ | Failed _ -> notify dependent
  | Pending { stage; dependents } as old ->
    if
      not
        (Atomic.Loc.compare_and_set [%atomic.loc source.state] old
           (Pending { stage; dependents = dependent :: dependents }))
    then add_dependent source dependent

(** Finishes [cell], unless it has already finished (as when a promise is
    resolved twice), and starts the tasks that depend on it. *)
and finish (cell : cell) (final : state) =
  match conclude cell final with
  | None -> ()
  | Some dependents ->
    wake_waiters ();
    List.iter notify dependents

(** Puts [cell] in its [final] state, unless it has already finished, and
    returns the dependents to notify. *)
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
  match f () with
  | result ->
    change_sleepers (List.filter (fun other -> other != sleeper));
    result
  | exception exn ->
    change_sleepers (List.filter (fun other -> other != sleeper));
    raise exn

(** Whether a domain sleeping inside a task is about to continue. *)
let sleeper_woken () =
  List.exists (fun sleeper -> sleeper.woken ()) (Atomic.get sleepers)

(** Called when a worker is about to sleep inside a task that does not run in a
    fiber. The pool may run another task in its place, on a new worker if
    necessary. Lean creates threads for this without limit. Here, when no more
    domains can be created, the worker is given something to run in a fiber
    instead of sleeping, and is not counted as blocked. *)
let worker_blocks () =
  allow_spawns ();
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

(** Sleeps until [woken ()], for at most [wait]. If the time runs out, which may
    be because a promise has been dropped in the meantime, collects unless
    another domain has just done so. Returns how long to sleep the next time. *)
let sleep_or_collect ~wait woken =
  let start = now () in
  sleep_until ~nanos:wait woken;
  if now () - start >= wait
  then (
    ignore (collect_for_promises () : bool);
    next_wait wait)
  else wait

(** Calls [drain_dropped ()], unless the code running in this domain holds a
    reference or a thunk ([Lean_ref.held]), for which a callback could wait
    indefinitely. In that case an idle worker, a wait that holds nothing or the
    end of the program resolves the dropped promises instead. *)
let drain_if_free () = if Lean_ref.held () = 0 then drain_dropped ()

(** Whether there are dropped promises for a wait in this domain to resolve. *)
let drainable () = Lean_ref.held () = 0 && has_dropped ()

(** A worker sleeps inside a task until [finished ()]. Any task that it runs in
    the meantime leaves its stack when it finishes or waits, whichever happens
    first. *)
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

(** A worker spins inside a task that it cannot leave, until [ready ()].
    [Lean_ref] waits in this way for a reference or a thunk held by another
    task, as it cannot be notified when the other task releases it. In the
    meantime the pool runs other tasks, possibly including the one that holds
    it, as in [worker_waits]. *)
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
           program waits for this task to continue, as it does in Lean, whose
           workers also spin in this case. *)
        asleep_until (fun () -> true) (fun () -> worker_spins ready)
      else
        while not (ready ()) do
          Unix.sleepf 0.000_05
        done)

(** A domain outside the pool waits for [finished ()]. If the pool is quiet, a
    task can now only be finished by another domain outside the pool, or by the
    dropping of a promise, which a collection finds. If, in addition, the main
    domain is asleep or is the calling domain, a collection is run immediately,
    if one is due ([collect_for_promises]). Otherwise collections are run from
    time to time, as in [worker_waits]. *)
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

(** The domain sleeps until [finished ()]. A task with a dedicated domain does
    not count as running while it sleeps, so the pool may be quiet then, as it
    may be while the workers sleep. A domain outside the pool may already be
    asleep here, when the waiting code is a callback on a dropped promise that
    the domain resolved during a wait. The domain is counted as asleep once, for
    the outermost wait. *)
let sleeps finished =
  asleep_until finished @@ fun () ->
  let context = context () in
  if Atomic.Loc.get [%atomic.loc context.in_pool]
  then worker_waits ~wait:first_wait finished
  else if Atomic.Loc.exchange [%atomic.loc context.asleep] true
  then outside_waits ~wait:first_wait finished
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
    Atomic.decr outside_waiting;
    Atomic.Loc.set [%atomic.loc context.asleep] false

(** Waits until one of [cells] has finished. Without a pool, only the dropping
    of a promise can make one finish. A task in a fiber is suspended, unless the
    waiting code was called from C, which no effect can cross. In that case the
    domain sleeps, as it does for a task that runs on its stack. *)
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
           no pool of workers to run it (the task manager has not been \
           started, LEAN_NUM_THREADS is 0, or domains cannot be created), and \
           no promise that it waits for has been dropped")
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

(** Whether [cell], which is ready to run, may be run by a domain that waits for
    it. A synchronous task is left to the code that finishes the task that it
    depends on, which starts such tasks in turn, as Lean does. A waiting task
    runs it only if the waiting task is itself synchronous. The waiting task may
    then be running in that same turn, in which case Lean panics. A dedicated
    task is left to its domain. Run by a waiting task of the pool, it would
    occupy a worker for as long as it ran. *)
let may_run_here (cell : cell) =
  if cell.priority = synchronous
  then in_synchronous_task ()
  else cell.priority <> dedicated

(** Waits for [cell] to finish, running it in the calling domain if nothing has
    started it. *)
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

(** Makes [task], which Lean code supplied, safe to use from the pool. *)
let shared (task : 'a t) : cell =
  Lean_share.share_value (Obj.repr task);
  task

let spawn_job job ~priority : cell =
  let cell = new_cell (Waiting job) ~priority in
  start (Start cell);
  cell

let failed_here exn : cell =
  { mark = Lean_mark.task;
    state = Failed (Lean_share.local (Obj.repr exn));
    canceled = false;
    priority = 0
  }

(** Runs [f ()] immediately in the calling domain and returns its task. As for a
    task of the pool, an exception is reported and kept for any caller that gets
    the value. *)
let[@inline] now ~what ~priority (f : unit -> cell) : cell =
  match f () with
  | cell -> cell
  | exception exn ->
    report_failure exn ~what ~priority;
    failed_here exn

(** Interprets a priority given by a client in the same way as
    [priority_of_nat]. A priority that is too high gets a dedicated domain. A
    negative priority, which Lean's [Task.Priority] cannot be, gets the lowest
    priority of the queues. *)
let checked priority =
  if priority > max_priority then dedicated else Int.max 0 priority

let spawn (f : unit -> 'a) ~priority : 'a t =
  let priority = checked priority in
  if serial ()
  then now ~what:"Task.spawn" ~priority (fun () -> pure (Obj.repr (f ())))
  else spawn_job (Run (Lean_share.share (Obj.repr f))) ~priority

(** Creates a task for [job], which uses the value of [source]. With [sync], the
    task runs where [source] finishes. *)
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

(** Applies [f] immediately, in the calling domain, to the value of [source],
    which has finished, and returns the resulting task. If [source] failed, its
    exception has already been reported. *)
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

(** Like [map], for functions that return [BaseIO] actions. *)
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

(** Returns the value of the first of [tasks] that has finished, waiting for one
    to finish if none has. *)
let wait_any (tasks : 'a t list) : 'a =
  let first () = List.find_opt finished tasks in
  if Option.is_none (first ()) && not (List.is_empty tasks)
  then wait_for tasks;
  match first () with
  | Some cell -> Obj.obj (result cell)
  | None -> failwith "IO.waitAny: expected a nonempty list of tasks, got []"

(** A task that is cancelled before it finishes passes the cancellation on to
    the tasks that depend on it ([conclude]). [conclude] reads [canceled] and
    then sets the final state, unless the state has changed in the meantime.
    [cancel] therefore replaces the state by an equal one once it has set
    [canceled], so that a concurrent [conclude] that read [canceled] too early
    tries again. *)
let rec cancel (cell : 'a t) =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done _ | Failed _ -> ()
  | Pending { stage; dependents } as old ->
    Atomic.Loc.set [%atomic.loc cell.canceled] true;
    (* [Sys.opaque_identity] prevents the compiler from using [old] as the new
       state, which must be a different block. *)
    let copy = Pending { stage = Sys.opaque_identity stage; dependents } in
    if not (Atomic.Loc.compare_and_set [%atomic.loc cell.state] old copy)
    then cancel cell

(** Whether the task being run has been cancelled. *)
let check_canceled () =
  match Atomic.Loc.get [%atomic.loc (context ()).current] with
  | None -> false
  | Some cell ->
    Atomic.Loc.get [%atomic.loc cell.canceled]
    || (Atomic.get scheduler).shutting_down

(** The [IO.TaskState] of the task: waiting, running or finished. No dropped
    promise is resolved here, as Lean code may hold a lock of the runtime (see
    [finalize]). *)
let state (cell : 'a t) =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Pending { stage = Waiting _; _ } -> 0
  | Pending { stage = Running | Promised; _ } -> 1
  | Done _ | Failed _ -> 2

(* Promises. Lean resolves a dropped promise to [none] when its reference count
   reaches zero. Here this happens later, after a collection has found the
   promise unreachable. That collection may be one that the program runs anyway,
   one run by a domain that has waited for a task for some time
   ([sleep_or_collect], [work]), or one run at the end of the program
   ([finalize]). *)

type 'a promise = { task : cell }

(* The promise is kept alive until it has been resolved. Apart from this, the
   caller only needs the task of the promise, which does not prevent the promise
   from being collected, and so treated as dropped, before this point. *)
let resolve_option (promise : 'a promise) (value : 'a option) =
  finish promise.task (Done (Lean_share.share (Obj.repr value)));
  ignore (Sys.opaque_identity promise : 'a promise)

(* The finaliser does not receive the promise, so that the weak pointer in
   [promises] is emptied by the collection that finds the promise unreachable.
   Like [promises], the finaliser only reaches the task through the
   registration, which releases the task when the promise is resolved. The
   contents of a resolved promise can therefore be collected as soon as the
   promise is. *)
let new_promise () : 'a promise =
  let task = new_cell Promised ~priority:0 in
  (* Not plain [Some task]: the promise is a block of the same shape, which the
     compiler might then share with this one, so that the registration would
     keep the promise alive. *)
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
   promises ([draining]), including the callbacks that it runs.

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
   reference or thunk ([Lean_ref.held], [drain_if_free]). The second is an idle
   worker ([work]), and the third is [finalize] itself. They are never resolved
   where Lean code may hold a lock of the runtime (on a reference being
   modified, a thunk being forced or a handle that it has locked), such as in
   [state] or the sleeps of [Lean_io], because a callback could then wait for
   that lock indefinitely. A collection run anywhere else only finds them. *)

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
    (* The queued tasks may block this domain, which would then never collect,
       so the dropped promises are found and resolved first. *)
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
