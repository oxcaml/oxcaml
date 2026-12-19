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

(** Input and output, processes and tasks for the Lean runtime. This module is
    included in [Lean_runtime], which describes how the functions named
    [lean_...] are called. An [IO] action returns [Ok result] or [Error error],
    which has the same layout as Lean's [EST.Out].

    The errors, the streams, the handles, the file system and the processes are
    in units of their own. Their types and the functions that Lean code calls
    are exported again here, under the same names, and are documented in those
    units. *)

(** {1 Errors}

    See [Lean_io_error]. *)

type io_error = Lean_io_error.io_error =
  | Already_exists of string option * string * int#
  | Other_error of string * int#
  | Resource_busy of string * int#
  | Resource_vanished of string * int#
  | Unsupported_operation of string * int#
  | Hardware_fault of string * int#
  | Unsatisfied_constraints of string * int#
  | Illegal_operation of string * int#
  | Protocol_error of string * int#
  | Time_expired of string * int#
  | Interrupted of string * string * int#
  | No_file_or_directory of string * string * int#
  | Invalid_argument of string option * string * int#
  | Permission_denied of string option * string * int#
  | Resource_exhausted of string option * string * int#
  | Inappropriate_type of string option * string * int#
  | No_such_thing of string option * string * int#
  | Unexpected_eof
  | User_error of string

type 'a io = 'a Lean_io_error.io

(** {1 Streams}

    See [Lean_stream]. *)

val make_valid_utf_8 : string -> string

type stream = Lean_stream.stream =
  { flush : unit -> unit io;
    read : nativeint -> unit -> Lean_sarray.Byte_array.t io;
    write : Lean_sarray.Byte_array.t -> unit -> unit io;
    get_line : unit -> string io;
    put_str : string -> unit -> unit io;
    is_tty : unit -> bool
  }

val lean_get_stdin : unit -> stream

val lean_get_stdout : unit -> stream

val lean_get_stderr : unit -> stream

val lean_get_set_stdin : stream -> stream

val lean_get_set_stdout : stream -> stream

val lean_get_set_stderr : stream -> stream

(** {1 Handles}

    See [Lean_handle]. *)

type handle = Lean_handle.handle

val lean_io_prim_handle_mk : string -> int# -> handle io

val lean_io_prim_handle_read :
  handle -> nativeint_u -> Lean_sarray.Byte_array.t io

val lean_io_prim_handle_get_line : handle -> String.t io

val lean_io_prim_handle_write : handle -> Lean_sarray.Byte_array.t -> unit io

val lean_io_prim_handle_put_str : handle -> string -> unit io

val lean_io_prim_handle_flush : handle -> unit io

val lean_io_prim_handle_rewind : handle -> unit io

val lean_io_prim_handle_truncate : handle -> unit io

val lean_io_prim_handle_is_tty : handle -> int#

val lean_io_prim_handle_lock : handle -> int# -> unit io

val lean_io_prim_handle_try_lock : handle -> int# -> bool io

val lean_io_prim_handle_unlock : handle -> unit io

(** {1 Files and directories}

    See [Lean_file_system]. *)

val lean_io_remove_file : string -> unit io

val lean_io_create_dir : string -> unit io

val lean_io_remove_dir : string -> unit io

val lean_io_rename : string -> string -> unit io

val lean_io_rename_if_new : string -> string -> unit io

val lean_io_hard_link : string -> string -> unit io

val lean_chmod : string -> int# -> unit io

val read_dir_entries : string -> (string * string) list io

val lean_io_current_dir : unit -> string io

val lean_io_realpath : string -> string io

val lean_io_app_path : unit -> string io

type system_time = Lean_file_system.system_time = private
  { sec : Lean_nat.lean_int;
    nsec : int#
  }

type metadata = Lean_file_system.metadata = private
  { accessed : system_time;
    modified : system_time;
    byte_size : int64_u;
    num_links : int64_u;
    file_type : int#
  }

val lean_io_metadata : string -> metadata io

val lean_io_symlink_metadata : string -> metadata io

val lean_io_create_tempfile : unit -> (handle * string) io

val lean_io_create_tempdir : unit -> string io

(** {1 Processes}

    See [Lean_process]. *)

val lean_io_process_get_current_dir : unit -> string io

val lean_io_process_set_current_dir : string -> unit io

val lean_io_process_get_pid : unit -> int#

type stdio_config = Lean_process.stdio_config

type process = Lean_process.process

type child = Lean_process.child = private
  { child_stdin : Lean_value.t;
    child_stdout : Lean_value.t;
    child_stderr : Lean_value.t;
    process : process
  }

val keep_signals : unit -> unit

val spawn :
  stdio_config ->
  cmd:String.t ->
  args:String.t list ->
  cwd:String.t option ->
  env:(String.t * String.t option) list ->
  inherit_env:bool -> setsid:bool -> child io

val lean_io_process_child_wait : stdio_config -> child -> int io

val lean_io_process_child_try_wait : stdio_config -> child -> int option io

val lean_io_process_child_kill : stdio_config -> child -> int# -> unit io

val lean_io_process_child_pid : stdio_config -> child -> int#

val lean_io_process_child_take_stdin :
  ('a : any). stdio_config -> child -> (Lean_value.t * child, 'a) result

val lean_io_exit : int# -> 'a

val lean_io_force_exit : int# -> 'a

(** {1 The environment, the clock, tasks and initialisation} *)

(** The value of an environment variable, if it is set: [IO.getEnv]. A name that
    is empty or contains ['='] or a NUL byte has no value. *)
val lean_io_getenv : string -> String.t option

(** The time in nanoseconds on a monotonic clock: [IO.monoNanosNow]. *)
val lean_io_mono_nanos_now : unit -> Lean_nat.nat

(** The time in milliseconds on a monotonic clock: [IO.monoMsNow]. *)
val lean_io_mono_ms_now : unit -> Lean_nat.nat

(** The given number of random bytes, read from [/dev/urandom]:
    [IO.getRandomBytes]. *)
val lean_io_get_random_bytes : nativeint_u -> Lean_sarray.Byte_array.t io

(** Sleeps for at least the given number of milliseconds, then calls the
    function: [dbgSleep]. The time is measured by the clock of
    [lean_io_mono_ms_now]. *)
val lean_dbg_sleep : int# -> (unit -> 'a) -> 'a

(** Runs an action and reports how long it took: [timeit]. Once the action has
    finished, writes the message and the duration of the action to the standard
    error of the task. *)
val lean_io_timeit : string -> (unit -> 'a io) -> 'a io

(** Runs an action, then writes the message to the standard error of the task:
    [allocprof]. As in Lean built without [RUNTIME_STATS], the message is
    followed by a note that allocation profiling data is not available. *)
val lean_io_allocprof : string -> (unit -> 'a io) -> 'a io

(** Records that the modules have been initialised, after which
    [lean_io_initializing] returns 0. This is the function of the same name in
    Lean's runtime, which the [main] function generated by Lean calls. *)
val lean_io_mark_end_initialization : unit -> unit

(** Whether the modules are still being initialised, as 1 or 0:
    [IO.initializing]. *)
val lean_io_initializing : unit -> int#

(** The heartbeats of the domain, modulo 2^64: [IO.getNumHeartbeats]. This is
    the number last set in the domain, by any task, plus the number of words
    that the domain has allocated in its minor heap since then. Lean counts
    allocations per thread. *)
val lean_io_get_num_heartbeats : unit -> Lean_nat.nat

(** Sets the heartbeats of the domain, modulo 2^64: [IO.setNumHeartbeats]. *)
val lean_io_set_heartbeats : Lean_nat.nat -> unit

(** An identifier for the thread: [IO.getTID]. It is the identifier of the
    process plus the number of the domain. A task of the pool may continue in
    another domain after it has waited for a task. *)
val lean_io_get_tid : unit -> int64_u

(** Allows tasks to run in parallel on a pool of domains. Until this is called,
    a task runs in the domain that creates it. This is the function of the same
    name in Lean's runtime, which the [main] function generated by Lean calls
    once the modules are initialised. *)
val lean_init_task_manager : unit -> unit

(** Waits for the queued and running tasks to finish. If there are tasks,
    workers or unresolved promises when it is called, [IO.checkCanceled] returns
    [true] in every task from then on. The pool is not shut down: a task created
    after this function returns still runs in the pool. This is the function of
    the same name in Lean's runtime. It is also called when the program
    exits. *)
val lean_finalize_task_manager : unit -> unit

(** Returns a task that has finished with the given value: [Task.pure]. *)
val lean_task_pure : 'a -> 'a Lean_task.t

(** Creates a task that runs the function with the given [Task.Priority]:
    [Task.spawn]. A priority above 8 gets a dedicated domain. Unlike in Lean, a
    task to which nothing refers still runs. *)
val lean_task_spawn : (unit -> 'a) -> Lean_nat.nat -> 'a Lean_task.t

(** The value of a task: Lean's [lean_task_get], which borrows the task. Here it
    is the same as [lean_task_get_own]. *)
val lean_task_get : 'a Lean_task.t -> 'a

(** The value of a task: [Task.get]. Waits for the task to finish, running it in
    the calling domain if nothing has started it and it is neither synchronous
    nor dedicated. An exception raised by the task is raised again. *)
val lean_task_get_own : 'a Lean_task.t -> 'a

(** Creates a task, with the given priority, that applies the function to the
    value of a task: [Task.map]. If the flag is not 0, the new task is
    synchronous and runs in the domain where the given task finishes. *)
val lean_task_map :
  ('a -> 'b) -> 'a Lean_task.t -> Lean_nat.nat -> int# -> 'b Lean_task.t

(** The task returned by the function for the value of a task, with the given
    priority: [Task.bind]. If the flag is not 0, the function is synchronous and
    runs in the domain where the given task finishes. *)
val lean_task_bind :
  'a Lean_task.t ->
  ('a -> 'b Lean_task.t) -> Lean_nat.nat -> int# -> 'b Lean_task.t

(** Creates a task that runs an action with the given [Task.Priority]:
    [BaseIO.asTask]. A priority above 8 gets a dedicated domain. *)
val lean_io_as_task : (unit -> 'a) -> Lean_nat.nat -> 'a Lean_task.t

(** Creates a task, with the given priority, that runs the action returned by
    the function for the value of a task: [BaseIO.mapTask]. If the flag is not
    0, the new task is synchronous and runs in the domain where the given task
    finishes. *)
val lean_io_map_task :
  ('a -> unit -> 'b) ->
  'a Lean_task.t -> Lean_nat.nat -> int# -> 'b Lean_task.t

(** The task returned by the action that the function returns for the value of a
    task, with the given priority: [BaseIO.bindTask]. If the flag is not 0, the
    action is synchronous and runs in the domain where the given task
    finishes. *)
val lean_io_bind_task :
  'a Lean_task.t ->
  ('a -> unit -> 'b Lean_task.t) -> Lean_nat.nat -> int# -> 'b Lean_task.t

(** The value of a task: [IO.wait]. Waits for the task to finish, running it in
    the calling domain if nothing has started it and it is not synchronous. *)
val lean_io_wait : 'a Lean_task.t -> 'a

(** Returns the value of the first task in a nonempty list that has finished,
    waiting for one to finish if none has: [IO.waitAny]. *)
val lean_io_wait_any : 'a Lean_task.t list -> 'a

(** Asks an unfinished task to stop: [IO.cancel]. The task can detect the
    request with [IO.checkCanceled]. *)
val lean_io_cancel : 'a Lean_task.t -> unit

(** The [IO.TaskState] of a task: [IO.getTaskState]. It is 0 if the task is
    waiting, 1 if it is running or is the task of an unresolved promise, and 2
    if it has finished. *)
val lean_io_get_task_state : 'a Lean_task.t -> int#

(** Creates an unresolved promise: [IO.Promise.new]. *)
val lean_io_promise_new : unit -> 'a Lean_task.promise

(** Resolves a promise with the given value, unless it has already been
    resolved: [IO.Promise.resolve]. *)
val lean_io_promise_resolve : 'a -> 'a Lean_task.promise -> unit

(** The task of a promise, whose value is [none] if the promise is dropped
    before it is resolved: [IO.Promise.result?]. The task finishes with [none]
    once a collection has found the promise unreachable, which may be some time
    after it is dropped, whereas Lean resolves it immediately. *)
val lean_io_promise_result_opt :
  'a Lean_task.promise -> 'a option Lean_task.t

(** Whether the running task has been cancelled or the program is ending, as 1
    or 0: [IO.checkCanceled]. Returns 0 outside a task. *)
val lean_io_check_canceled : unit -> int#

(** Returns the value of an action run when a module is initialised. If the
    action failed, flushes standard output, prints "uncaught exception: "
    followed by the error and ends the program with exit code 1, without waiting
    for tasks, as the [main] function generated by Lean does. This is not a
    function of Lean's runtime: the compiler emits calls to it. *)
val oxcaml_run_init : Lean_value.t io -> Lean_value.t
