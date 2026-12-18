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
    which has the same layout as Lean's [EST.Out]. *)

(** Lean's [IO.Error], with the same constructors in the same order. Lean code
    reads values of this type, and [Lean_runtime] creates them. *)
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

(** Converts bytes from outside the program to a valid UTF-8 string in the same
    way as Lean's [lean_mk_string_from_bytes]. Each invalid sequence, consisting
    of a byte that does not start a character and the continuation bytes after
    it, is replaced by U+FFFD. *)
val make_valid_utf_8 : string -> string

(** Lean's [IO.FS.Stream], with the same fields in the same order. Lean code
    creates and reads values of this type. *)
type stream =
  { flush : unit -> unit io;
    read : nativeint -> unit -> Lean_sarray.Byte_array.t io;
    write : Lean_sarray.Byte_array.t -> unit -> unit io;
    get_line : unit -> string io;
    put_str : string -> unit -> unit io;
    is_tty : unit -> bool
  }

(** The standard input of the running task: [IO.getStdin]. Unless it has been
    replaced, this is a stream that reads the standard input of the process, one
    task at a time. As in C, a read first flushes standard output if both are
    terminals. *)
val lean_get_stdin : unit -> stream

(** The standard output of the running task: [IO.getStdout]. Unless it has been
    replaced, this is a stream that writes to the standard output of the
    process, one complete write at a time. The output reaches the descriptor
    when C's [stdout] would write it: after each line on a terminal, and
    otherwise each time a buffer of the size that C uses for the file is full.
*)
val lean_get_stdout : unit -> stream

(** The standard error of the running task: [IO.getStderr]. Unless it has been
    replaced, this is a stream that writes to the standard error of the process,
    one complete write at a time, and flushes after each write. *)
val lean_get_stderr : unit -> stream

(** Replaces the standard input of the running task and returns the old one:
    [IO.setStdin]. The stream moves with the task from one domain to another,
    and other tasks keep their own. *)
val lean_get_set_stdin : stream -> stream

(** Replaces the standard output of the running task and returns the old one:
    [IO.setStdout]. The stream moves with the task from one domain to another,
    and other tasks keep their own. *)
val lean_get_set_stdout : stream -> stream

(** Replaces the standard error of the running task and returns the old one:
    [IO.setStderr]. The stream moves with the task from one domain to another,
    and other tasks keep their own. *)
val lean_get_set_stderr : stream -> stream

(** An [IO.FS.Handle]. *)
type handle

(** Opens the file at a path in an [IO.FS.Mode]: [IO.FS.Handle.mk]. The modes
    are [read], [write], [writeNew], [readWrite] and [append], numbered from 0,
    and the file is opened as C's [fopen] opens it. Writes are flushed
    immediately. The handle is closed once a collection has found it
    unreachable, which may be some time after it becomes unreachable, whereas
    Lean closes it immediately. *)
val lean_io_prim_handle_mk : string -> int# -> handle io

(** Reads from a handle until the given number of bytes has been read or the
    input ends, as C's [fread] does: [IO.FS.Handle.read]. As in Lean, after a
    read that returned the last bytes of the input, the next read returns
    nothing, even if more input has arrived, unless it asks for at least as many
    bytes as C's buffer for the file contains. *)
val lean_io_prim_handle_read :
  handle -> nativeint_u -> Lean_sarray.Byte_array.t io

(** Reads the next line from a handle, including its terminator:
    [IO.FS.Handle.getLine]. If the input ends before a terminator, returns the
    rest of the input, which is empty if nothing is left. As in Lean, the result
    is also empty after a read that returned the last bytes of the input, even
    if more input has arrived. Invalid UTF-8 is replaced by U+FFFD. *)
val lean_io_prim_handle_get_line : handle -> String.t io

(** Writes the bytes to a handle and flushes it: [IO.FS.Handle.write]. An empty
    write succeeds even on a handle that cannot write. *)
val lean_io_prim_handle_write : handle -> Lean_sarray.Byte_array.t -> unit io

(** Writes the string to a handle and flushes it: [IO.FS.Handle.putStr]. An
    empty write succeeds even on a handle that cannot write. *)
val lean_io_prim_handle_put_str : handle -> string -> unit io

(** Flushes a handle: [IO.FS.Handle.flush]. Writes are already flushed
    immediately. *)
val lean_io_prim_handle_flush : handle -> unit io

(** Moves a handle to the start of its file: [IO.FS.Handle.rewind]. Like C's
    [fseek], this fails on a pipe. *)
val lean_io_prim_handle_rewind : handle -> unit io

(** Truncates the file of a handle at the current position:
    [IO.FS.Handle.truncate]. *)
val lean_io_prim_handle_truncate : handle -> unit io

(** Whether a handle is a terminal, as 1 or 0: [IO.FS.Handle.isTty]. *)
val lean_io_prim_handle_is_tty : handle -> int#

(** Acquires the file lock ([flock]) of a handle, waiting until it is available:
    [IO.FS.Handle.lock]. The lock is exclusive if the flag is not 0. A dropped
    handle of this program may hold the lock until a collection finds it, so
    this function collects from time to time. *)
val lean_io_prim_handle_lock : handle -> int# -> unit io

(** Acquires the file lock ([flock]) of a handle if it is available immediately,
    and returns whether it did so: [IO.FS.Handle.tryLock]. The lock is exclusive
    if the flag is not 0. *)
val lean_io_prim_handle_try_lock : handle -> int# -> bool io

(** Releases the file lock ([flock]) of a handle: [IO.FS.Handle.unlock]. *)
val lean_io_prim_handle_unlock : handle -> unit io

(** Removes a file: [IO.FS.removeFile]. *)
val lean_io_remove_file : string -> unit io

(** Creates a directory: [IO.FS.createDir]. *)
val lean_io_create_dir : string -> unit io

(** Removes an empty directory: [IO.FS.removeDir]. *)
val lean_io_remove_dir : string -> unit io

(** Renames a file or directory, replacing the target: [IO.FS.rename]. *)
val lean_io_rename : string -> string -> unit io

(** Renames a file or directory atomically, failing if the target exists:
    [IO.FS.renameIfNew]. As in Lean, this fails where neither the operating
    system nor the file system supports such a rename. *)
val lean_io_rename_if_new : string -> string -> unit io

(** Creates the second path as a hard link to the file at the first:
    [IO.FS.hardLink]. *)
val lean_io_hard_link : string -> string -> unit io

(** Sets the permission bits of a file to the given mode:
    [IO.Prim.setAccessRights]. *)
val lean_chmod : string -> int# -> unit io

(** The entries of a directory, as pairs of the path of the directory and the
    name of the entry. For [Lean_runtime]. *)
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
    in bytes, the number of hard links and the [IO.FS.FileType] ([dir], [file],
    [symlink] or [other], numbered from 0). *)
type metadata = private
  { accessed : system_time;
    modified : system_time;
    byte_size : int64_u;
    num_links : int64_u;
    file_type : int#
  }

(** The metadata of a file, following symbolic links:
    [System.FilePath.metadata]. The times are rounded to the precision of a
    [float]. *)
val lean_io_metadata : string -> metadata io

(** The metadata of a file, or of a symbolic link itself:
    [System.FilePath.symlinkMetadata]. The times are rounded to the precision of
    a [float]. *)
val lean_io_symlink_metadata : string -> metadata io

(** Creates a new empty file, readable and writable only by its owner, in the
    directory for temporary files: [IO.FS.createTempFile]. Returns a handle open
    for reading and writing the file, and the path of the file. *)
val lean_io_create_tempfile : unit -> (handle * string) io

(** Creates a new directory, usable only by its owner, in the directory for
    temporary files, and returns its path: [IO.FS.createTempDir]. *)
val lean_io_create_tempdir : unit -> string io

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

(** The working directory of the process: [IO.Process.getCurrentDir]. *)
val lean_io_process_get_current_dir : unit -> string io

(** Changes the working directory of the process: [IO.Process.setCurrentDir]. *)
val lean_io_process_set_current_dir : string -> unit io

(** The identifier of the process: [IO.Process.getPID]. *)
val lean_io_process_get_pid : unit -> int#

(** An identifier for the thread: [IO.getTID]. It is the identifier of the
    process plus the number of the domain. A task of the pool may continue in
    another domain after it has waited for a task. *)
val lean_io_get_tid : unit -> int64_u

(** Lean's [IO.Process.StdioConfig]: how each standard stream of a child is
    connected ([piped], [inherit] or [null], numbered from 0). *)
type stdio_config

(** A child process, with its identifier and, once it has been collected, its
    exit code. Several tasks may wait for the same child. *)
type process

(** Lean's [IO.Process.Child], which Lean code reads. *)
type child = private
  { child_stdin : Obj.t;
    child_stdout : Obj.t;
    child_stderr : Obj.t;
    process : process
  }

(** After this is called, starting a process leaves the handling of [SIGPIPE]
    unchanged. Until then, each start sets [SIGPIPE] to be ignored, as Lean does
    when a program starts. *)
val keep_signals : unit -> unit

(** Starts a process. For [Lean_runtime], which reads the arguments from Lean's
    [IO.Process.SpawnArgs]. *)
val spawn :
  stdio_config ->
  cmd:String.t ->
  args:String.t list ->
  cwd:String.t option ->
  env:(String.t * String.t option) list ->
  inherit_env:bool -> setsid:bool -> child io

(** Waits for a child to exit and returns its exit code:
    [IO.Process.Child.wait]. If a signal ended the child, the code is 128 plus
    the number of the signal. *)
val lean_io_process_child_wait : stdio_config -> child -> int io

(** The exit code of a child if it has exited, without waiting:
    [IO.Process.Child.tryWait]. Returns [None] while another task is waiting for
    the child, since that task is the one to collect the exit code. *)
val lean_io_process_child_try_wait : stdio_config -> child -> int option io

(** Sends [SIGKILL] to a child if the flag is not 0, and [SIGTERM] otherwise:
    [IO.Process.Child.kill]. A child started with [setsid] is signalled together
    with its process group, even after it has exited. Any other child that has
    exited and been waited for is not signalled. *)
val lean_io_process_child_kill : stdio_config -> child -> int# -> unit io

(** The process identifier of a child: [IO.Process.Child.pid]. *)
val lean_io_process_child_pid : stdio_config -> child -> int#

(** The standard input of a child, and the child without it:
    [IO.Process.Child.takeStdin]. The caller must keep the returned child and
    drop the one passed in. The pipe is closed, and the child sees the end of
    its input, once a collection has found the handle unreachable. *)
val lean_io_process_child_take_stdin :
  ('a : any). stdio_config -> child -> (Obj.t * child, 'a) result

(** Ends the program with the given exit code: [IO.Process.exit]. Flushes the
    standard channels and, on the main domain only, runs the functions
    registered with [at_exit]. Does not wait for tasks. *)
val lean_io_exit : int# -> 'a

(** Ends the process immediately with the given exit code:
    [IO.Process.forceExit]. As with C's [_Exit], nothing is run or flushed. *)
val lean_io_force_exit : int# -> 'a

(** Allows tasks to run in parallel on a pool of domains. Until this is called,
    a task runs in the domain that creates it. This is the function of the same
    name in Lean's runtime, which the [main] function generated by Lean calls
    once the modules are initialised. *)
val lean_init_task_manager : unit -> unit

(** Waits for the queued and running tasks to finish, then shuts the pool down
    permanently. [IO.checkCanceled] returns [true] in those tasks during the
    wait. This is the function of the same name in Lean's runtime. It is also
    called when the program exits. *)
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
    the calling domain if nothing has started it and it is not synchronous. An
    exception raised by the task is raised again. *)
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

(** Shares a constant of a module once it has been computed, so that every
    domain can reach it, and returns the constant. This is not a function of
    Lean's runtime: the compiler emits calls to it. *)
val oxcaml_mark_persistent : Obj.t -> Obj.t

(** Returns the value of an action run when a module is initialised, shared in
    the same way as by [oxcaml_mark_persistent]. If the action failed, flushes
    standard output, prints "uncaught exception: " followed by the error and
    ends the program with exit code 1, without waiting for tasks, as the [main]
    function generated by Lean does. This is not a function of Lean's runtime:
    the compiler emits calls to it. *)
val oxcaml_run_init : Obj.t io -> Obj.t
