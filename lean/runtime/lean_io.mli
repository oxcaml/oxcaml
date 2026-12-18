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

(** Input and output, processes and tasks for the Lean runtime. [Lean_runtime]
    includes this module: see there for how the functions named [lean_...] are
    called. An [IO] action returns [Ok result] or [Error error], which is how
    Lean's [EST.Out] is laid out. *)

(** Lean's [IO.Error], constructor for constructor: Lean code reads it, and
    [Lean_runtime] makes one. *)
type io_error =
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

(** The result of an [IO] or [BaseIO] action: [Ok] with its value, or [Error]
    with Lean's [IO.Error]. *)
type 'a io = ('a, io_error) result

(** Bytes from outside the program as a valid UTF-8 string, as Lean's
    [lean_mk_string_from_bytes] makes one: each invalid sequence, a byte that
    does not start a character and the continuation bytes after it, becomes
    U+FFFD. *)
val make_valid_utf_8 : string -> string

(** A new reference that holds the value: [ST.Prim.mkRef]. *)
val lean_st_mk_ref : Obj.t -> Lean_ref.t

(** The value of a reference: [ST.Prim.Ref.get]. A shared reference that a
    [lean_st_ref_take] has emptied is waited for; reading one that is not shared
    then ends the program with Lean's internal panic "null reference read". *)
val lean_st_ref_get : Lean_ref.t -> Obj.t

(** Stores the value in a reference, which does not wait: [ST.Prim.Ref.put].
    After [lean_st_ref_take], this is how the reference is given back. What is
    stored in a shared reference is shared first. *)
val lean_st_ref_put : Lean_ref.t -> Obj.t -> unit

(** The value of a reference, which is empty until [lean_st_ref_put] fills it
    again: [ST.Prim.Ref.take]. Lean's [modify] is a take followed by a put,
    which is thus atomic on a shared reference: meanwhile reading, taking or
    swapping it waits. On a reference that is not shared, that ends the program
    with Lean's internal panic "null reference read". *)
val lean_st_ref_take : Lean_ref.t -> Obj.t

(** Whether two references are the same one, as 1 or 0: [ST.Prim.Ref.ptrEq]. *)
val lean_st_ref_ptr_eq : Lean_ref.t -> Lean_ref.t -> int#

(** Stores the value in a reference and returns the one it replaces:
    [ST.Prim.Ref.swap]. A shared reference that a [lean_st_ref_take] has emptied
    is waited for, and what is stored in it is shared first. *)
val lean_st_ref_swap : Lean_ref.t -> Obj.t -> Obj.t

(** Lean's [IO.FS.Stream], field for field: Lean code makes and reads it. *)
type stream =
  { flush : unit -> unit io;
    read : nativeint -> unit -> Lean_sarray.Byte_array.t io;
    write : Lean_sarray.Byte_array.t -> unit -> unit io;
    get_line : unit -> string io;
    put_str : string -> unit -> unit io;
    is_tty : unit -> bool
  }

(** The standard input of the task being run: [IO.getStdin]. Unless replaced, a
    stream that reads the standard input of the process, one task at a time,
    after flushing standard output. *)
val lean_get_stdin : unit -> stream

(** The standard output of the task being run: [IO.getStdout]. Unless replaced,
    a stream that writes the standard output of the process, one whole write at
    a time. *)
val lean_get_stdout : unit -> stream

(** The standard error of the task being run: [IO.getStderr]. Unless replaced, a
    stream that writes the standard error of the process, one whole write at a
    time, flushing each. *)
val lean_get_stderr : unit -> stream

(** Replaces the standard input of the task being run, and returns the old one:
    [IO.setStdin]. The stream goes with the task from one domain to another,
    while other tasks keep theirs. *)
val lean_get_set_stdin : stream -> stream

(** Replaces the standard output of the task being run, and returns the old one:
    [IO.setStdout]. The stream goes with the task from one domain to another,
    while other tasks keep theirs. *)
val lean_get_set_stdout : stream -> stream

(** Replaces the standard error of the task being run, and returns the old one:
    [IO.setStderr]. The stream goes with the task from one domain to another,
    while other tasks keep theirs. *)
val lean_get_set_stderr : stream -> stream

(** An [IO.FS.Handle]. *)
type handle

(** Opens the file at a path in an [IO.FS.Mode] ([read], [write], [writeNew],
    [readWrite] or [append], numbered from 0), as C's [fopen] opens it:
    [IO.FS.Handle.mk]. Writes are flushed at once. The handle is closed some
    time after it becomes unreachable, once a collection has found it, rather
    than at once as in Lean. *)
val lean_io_prim_handle_mk : string -> int# -> handle io

(** Reads from a handle until there are that many bytes or the input ends, as
    C's [fread] does: [IO.FS.Handle.read]. *)
val lean_io_prim_handle_read :
  handle -> nativeint_u -> Lean_sarray.Byte_array.t io

(** The next line from a handle, with its terminator, or what is left at the end
    of the input, which is empty there: [IO.FS.Handle.getLine]. Invalid UTF-8
    becomes U+FFFD. *)
val lean_io_prim_handle_get_line : handle -> String.t io

(** Writes the bytes to a handle and flushes it: [IO.FS.Handle.write]. Writing
    nothing succeeds even on a handle that cannot write. *)
val lean_io_prim_handle_write : handle -> Lean_sarray.Byte_array.t -> unit io

(** Writes the string to a handle and flushes it: [IO.FS.Handle.putStr]. Writing
    nothing succeeds even on a handle that cannot write. *)
val lean_io_prim_handle_put_str : handle -> string -> unit io

(** Flushes what has been written to a handle: [IO.FS.Handle.flush]. Writes are
    flushed at once anyway. *)
val lean_io_prim_handle_flush : handle -> unit io

(** Moves a handle to the start of its file: [IO.FS.Handle.rewind]. As C's
    [fseek], this fails on a pipe. *)
val lean_io_prim_handle_rewind : handle -> unit io

(** Truncates the file of a handle at the current position:
    [IO.FS.Handle.truncate]. *)
val lean_io_prim_handle_truncate : handle -> unit io

(** Whether a handle is a terminal, as 1 or 0: [IO.FS.Handle.isTty]. *)
val lean_io_prim_handle_is_tty : handle -> int#

(** Takes the file lock ([flock]) of a handle, exclusive if the flag is not 0,
    waiting until it can: [IO.FS.Handle.lock]. A handle of this program that has
    been dropped may hold the lock until a collection finds it, so this collects
    now and then. *)
val lean_io_prim_handle_lock : handle -> int# -> unit io

(** Takes the file lock ([flock]) of a handle, exclusive if the flag is not 0,
    if it can at once, and returns whether it did: [IO.FS.Handle.tryLock]. *)
val lean_io_prim_handle_try_lock : handle -> int# -> bool io

(** Releases the file lock ([flock]) of a handle: [IO.FS.Handle.unlock]. *)
val lean_io_prim_handle_unlock : handle -> unit io

(** Removes a file: [IO.FS.removeFile]. *)
val lean_io_remove_file : string -> unit io

(** Makes a directory: [IO.FS.createDir]. *)
val lean_io_create_dir : string -> unit io

(** Removes an empty directory: [IO.FS.removeDir]. *)
val lean_io_remove_dir : string -> unit io

(** Renames a file or directory, replacing the target: [IO.FS.rename]. *)
val lean_io_rename : string -> string -> unit io

(** Renames a file or directory atomically, failing if the target exists:
    [IO.FS.renameIfNew]. As in Lean, this fails where neither the system nor the
    file system can do that. *)
val lean_io_rename_if_new : string -> string -> unit io

(** Makes the second path a hard link to the file at the first:
    [IO.FS.hardLink]. *)
val lean_io_hard_link : string -> string -> unit io

(** Sets the permission bits of a file to the given mode:
    [IO.Prim.setAccessRights]. *)
val lean_chmod : string -> int# -> unit io

(** The entries of a directory, each with its path. For [Lean_runtime]. *)
val read_dir_entries : string -> (string * string) list io

(** The working directory of the process: [IO.currentDir]. *)
val lean_io_current_dir : unit -> string io

(** The canonical absolute path of a file, with symbolic links resolved:
    [IO.FS.realPath]. As in Lean, any failure is reported as no such file. *)
val lean_io_realpath : string -> string io

(** The canonical absolute path of the program being run: [IO.appPath]. *)
val lean_io_app_path : unit -> string io

(** Lean's [IO.FS.SystemTime] and [IO.FS.Metadata], which Lean code reads. *)
type system_time = private
  { sec : Lean_nat.lean_int;
    nsec : int#
  }

(** Lean's [IO.FS.Metadata]: the times of last access and modification, the size
    in bytes, the number of hard links, and the [IO.FS.FileType] ([dir], [file],
    [symlink] or [other], numbered from 0). *)
type metadata = private
  { accessed : system_time;
    modified : system_time;
    byte_size : int64_u;
    num_links : int64_u;
    file_type : int#
  }

(** The metadata of a file, following symbolic links:
    [System.FilePath.metadata]. The times are rounded to what a [float] can
    hold. *)
val lean_io_metadata : string -> metadata io

(** The metadata of a file, or of a symbolic link itself:
    [System.FilePath.symlinkMetadata]. The times are rounded to what a [float]
    holds. *)
val lean_io_symlink_metadata : string -> metadata io

(** Makes a new empty file that only its owner can read and write, in the
    directory for temporary files, and returns a handle that reads and writes
    it, and its path: [IO.FS.createTempFile]. *)
val lean_io_create_tempfile : unit -> (handle * string) io

(** Makes a new directory that only its owner can use, in the directory for
    temporary files, and returns its path: [IO.FS.createTempDir]. *)
val lean_io_create_tempdir : unit -> string io

(** The value of an environment variable, if it is set: [IO.getEnv]. A name that
    is empty, or contains ['='] or a NUL byte, has none. *)
val lean_io_getenv : string -> String.t option

(** The time in nanoseconds by a clock that is never set: [IO.monoNanosNow]. *)
val lean_io_mono_nanos_now : unit -> Lean_nat.nat

(** The time in milliseconds by a clock that is never set: [IO.monoMsNow]. *)
val lean_io_mono_ms_now : unit -> Lean_nat.nat

(** That many random bytes, from [/dev/urandom]: [IO.getRandomBytes]. *)
val lean_io_get_random_bytes : nativeint_u -> Lean_sarray.Byte_array.t io

(** Sleeps for at least that many milliseconds, by the clock of
    [lean_io_mono_ms_now], then calls the function: [dbgSleep]. *)
val lean_dbg_sleep : int# -> (unit -> 'a) -> 'a

(** Runs an action, then writes the message and how long the action took to the
    standard error of the task, after flushing standard output: [timeit]. *)
val lean_io_timeit : string -> (unit -> 'a io) -> 'a io

(** Runs an action, then writes the message to the standard error of the task,
    saying that allocation profiling data is not available, as Lean built
    without [RUNTIME_STATS] does: [allocprof]. *)
val lean_io_allocprof : string -> (unit -> 'a io) -> 'a io

(** Records that the modules have been initialised, after which
    [lean_io_initializing] is 0: Lean's runtime function of that name, which the
    [main] that Lean generates calls. *)
val lean_io_mark_end_initialization : unit -> unit

(** Whether the modules are still being initialised, as 1 or 0:
    [IO.initializing]. *)
val lean_io_initializing : unit -> int#

(** The heartbeats of the domain, modulo 2^64: [IO.getNumHeartbeats]. They are
    the number last set in the domain, by any task, plus the words that the
    domain has allocated in its minor heap since. Lean counts allocations in
    each thread. *)
val lean_io_get_num_heartbeats : unit -> Lean_nat.nat

(** Sets the heartbeats of the domain, modulo 2^64: [IO.setNumHeartbeats]. *)
val lean_io_set_heartbeats : Lean_nat.nat -> unit

(** The working directory of the process: [IO.Process.getCurrentDir]. *)
val lean_io_process_get_current_dir : unit -> string io

(** Changes the working directory of the process: [IO.Process.setCurrentDir]. *)
val lean_io_process_set_current_dir : string -> unit io

(** The identifier of the process: [IO.Process.getPID]. *)
val lean_io_process_get_pid : unit -> int#

(** An identifier of the thread: [IO.getTID]. It is the identifier of the
    process plus the number of the domain; a task of the pool may go on in
    another domain after it has waited for a task. *)
val lean_io_get_tid : unit -> int64_u

(** Lean's [IO.Process.StdioConfig]: how each standard stream of a child is
    connected ([piped], [inherit] or [null], numbered from 0). *)
type stdio_config

(** A child process: its identifier, and its exit code once that has been
    collected, which several tasks may wait for. *)
type process

(** Lean's [IO.Process.Child], which Lean code reads. *)
type child = private
  { child_stdin : Obj.t;
    child_stdout : Obj.t;
    child_stderr : Obj.t;
    process : process
  }

(** From now on, starting a process leaves [SIGPIPE] as it is. Until then each
    start sets it to be ignored, as Lean does when a program starts. *)
val keep_signals : unit -> unit

(** Starts a process. For [Lean_runtime], which reads the arguments from
    Lean's [IO.Process.SpawnArgs]. *)
val spawn :
  stdio_config ->
  cmd:String.t ->
  args:String.t list ->
  cwd:String.t option ->
  env:(String.t * String.t option) list ->
  inherit_env:bool -> setsid:bool -> child io

(** Waits for a child to exit and returns its exit code, 128 plus the number of
    the signal if a signal ended it: [IO.Process.Child.wait]. *)
val lean_io_process_child_wait : stdio_config -> child -> int io

(** The exit code of a child if it has exited, without waiting:
    [IO.Process.Child.tryWait]. [None] while another task waits for the child,
    which is then the one to find out. *)
val lean_io_process_child_try_wait : stdio_config -> child -> int option io

(** Sends [SIGKILL] to a child if the flag is not 0, [SIGTERM] otherwise:
    [IO.Process.Child.kill]. A child started with [setsid] is signalled with its
    process group, even after it has exited; another child that has exited and
    been waited for is not signalled. *)
val lean_io_process_child_kill : stdio_config -> child -> int# -> unit io

(** The process identifier of a child: [IO.Process.Child.pid]. *)
val lean_io_process_child_pid : stdio_config -> child -> int#

(** The standard input of a child, and the child without it:
    [IO.Process.Child.takeStdin]. The caller is to keep the child returned and
    drop the one given: the pipe is closed, and the child sees the end of its
    input, once a collection has found the handle unreachable. *)
val lean_io_process_child_take_stdin :
  ('a : any). stdio_config -> child -> (Obj.t * child, 'a) result

(** Ends the program with the exit code, running the functions given to
    [at_exit] and flushing the standard channels: [IO.Process.exit]. It does not
    wait for tasks. *)
val lean_io_exit : int# -> 'a

(** Ends the process with the exit code at once, as C's [_Exit] does, running
    nothing and flushing nothing: [IO.Process.forceExit]. *)
val lean_io_force_exit : int# -> 'a

(** Lets tasks run in parallel, on a pool of domains; until then a task runs
    where it is created: Lean's runtime function of that name, which the [main]
    that Lean generates calls once the modules are initialised. *)
val lean_init_task_manager : unit -> unit

(** Lets the tasks that are queued or running finish, with [IO.checkCanceled]
    true in them, and ends the pool for good: Lean's runtime function of that
    name. It is also run when the program exits. *)
val lean_finalize_task_manager : unit -> unit

(** A task that has finished with the value: [Task.pure]. *)
val lean_task_pure : 'a -> 'a Lean_task.t

(** A task that runs the function, with the given [Task.Priority]: [Task.spawn].
    A priority above 8 gets a domain of its own. Unlike in Lean, a task that
    nothing refers to still runs. *)
val lean_task_spawn : (unit -> 'a) -> Lean_nat.nat -> 'a Lean_task.t

(** The value of a task, waiting for it to finish: Lean's [lean_task_get], which
    borrows the task, and which is the same as [lean_task_get_own] here. *)
val lean_task_get : 'a Lean_task.t -> 'a

(** The value of a task, waiting for it to finish, or running it here if nothing
    has started it and it is not synchronous: [Task.get]. An exception that the
    task raised is raised again. *)
val lean_task_get_own : 'a Lean_task.t -> 'a

(** The task of the function applied to the value of a task, with the given
    priority: [Task.map]. If the flag is not 0, it is synchronous: it runs where
    that task finishes. *)
val lean_task_map :
  ('a -> 'b) -> 'a Lean_task.t -> Lean_nat.nat -> int# -> 'b Lean_task.t

(** The task that the function returns for the value of a task, with the given
    priority: [Task.bind]. If the flag is not 0, the function is synchronous: it
    runs where that task finishes. *)
val lean_task_bind :
  'a Lean_task.t ->
  ('a -> 'b Lean_task.t) -> Lean_nat.nat -> int# -> 'b Lean_task.t

(** A task that runs an action, with the given [Task.Priority]: [BaseIO.asTask].
    A priority above 8 gets a domain of its own. *)
val lean_io_as_task : (unit -> 'a) -> Lean_nat.nat -> 'a Lean_task.t

(** The task of the action that the function returns for the value of a task,
    with the given priority: [BaseIO.mapTask]. If the flag is not 0, it is
    synchronous: it runs where that task finishes. *)
val lean_io_map_task :
  ('a -> unit -> 'b) ->
  'a Lean_task.t -> Lean_nat.nat -> int# -> 'b Lean_task.t

(** The task that the action, which the function returns for the value of a
    task, returns, with the given priority: [BaseIO.bindTask]. If the flag is
    not 0, the action is synchronous: it runs where that task finishes. *)
val lean_io_bind_task :
  'a Lean_task.t ->
  ('a -> unit -> 'b Lean_task.t) -> Lean_nat.nat -> int# -> 'b Lean_task.t

(** The value of a task, waiting for it to finish: [IO.wait]. *)
val lean_io_wait : 'a Lean_task.t -> 'a

(** The value of the first of a nonempty list of tasks to have finished, waiting
    for one if need be: [IO.waitAny]. *)
val lean_io_wait_any : 'a Lean_task.t list -> 'a

(** Asks a task that has not finished to stop: [IO.cancel]. The task sees it
    with [IO.checkCanceled]. *)
val lean_io_cancel : 'a Lean_task.t -> unit

(** The [IO.TaskState] of a task: 0 if it waits, 1 if it runs or is the task of
    a promise not yet resolved, 2 if it has finished: [IO.getTaskState]. *)
val lean_io_get_task_state : 'a Lean_task.t -> int#

(** A new promise, not yet resolved: [IO.Promise.new]. *)
val lean_io_promise_new : unit -> 'a Lean_task.promise

(** Resolves a promise to the value, unless it has been resolved already:
    [IO.Promise.resolve]. *)
val lean_io_promise_resolve : 'a -> 'a Lean_task.promise -> unit

(** The task of a promise, whose value is [none] if the promise is dropped
    before it is resolved: [IO.Promise.result?]. That happens some time after
    the drop, once a collection has found it, rather than at once as in Lean. *)
val lean_io_promise_result_opt :
  'a Lean_task.promise -> 'a option Lean_task.t

(** Whether the task being run has been cancelled, or the program is ending, as
    1 or 0: [IO.checkCanceled]. Outside a task, 0. *)
val lean_io_check_canceled : unit -> int#

(** Shares a constant of a module, once it has been computed, so that every
    domain can reach it, and returns it. Not a function of Lean's runtime: the
    compiler calls it. *)
val oxcaml_mark_persistent : Obj.t -> Obj.t

(** The value of an action run when a module is initialised, shared as
    [oxcaml_mark_persistent] shares it. If the action failed, this prints
    "uncaught exception: " and the error, and ends the program with exit code 1,
    as the [main] that Lean generates does. Not a function of Lean's runtime:
    the compiler calls it. *)
val oxcaml_run_init : Obj.t io -> Obj.t
