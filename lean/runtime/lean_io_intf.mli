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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** The functions of [Lean_io] that Lean code calls. [Lean_io] and
    [Lean_runtime] include this signature. *)

(** The functions that Lean code calls for input and output and for processes,
    each under the name that its [@[extern]] declaration has in Lean. Two
    functions have no such declaration: [Lean_program] calls
    [lean_io_mark_end_initialization], and the compiler emits the calls to
    [oxcaml_run_init]. [Lean_runtime] describes how they are called and how
    their arguments are represented. As in Lean, a function that takes a path
    returns an error if the path contains a NUL byte.
    [lean_io_process_set_current_dir] does so too, where Lean uses the part of
    the path before that byte. *)
module type S = sig
  (** A Lean [Bool]: see [Lean_prim.lean_bool]. *)
  type lean_bool := Lean_prim.lean_bool

  (** The result of an [IO] action: see [Lean_io.io]. *)
  type 'a io

  (** Lean's [IO.FS.Stream]: see [Lean_stream.stream]. *)
  type stream := Lean_stream.stream

  (** Lean's [IO.FS.Handle]: see [Lean_handle.handle]. *)
  type handle := Lean_handle.handle

  (** Lean's [IO.FS.Metadata]: see [Lean_file_system.metadata]. *)
  type metadata := Lean_file_system.metadata

  (** Lean's [IO.Process.StdioConfig]: see [Lean_process.stdio_config]. Lean
      passes it to each function that takes a child. None of them uses it. *)
  type stdio_config := Lean_process.stdio_config

  (** Lean's [IO.Process.Child]: see [Lean_process.child]. *)
  type child := Lean_process.child

  (** {1 Streams}

      See [Lean_stream]. *)

  (** The standard input of the running task: [IO.getStdin]. Unless it has been
      replaced, this is a stream that reads the standard input of the process,
      one task at a time. *)
  val lean_get_stdin : unit -> stream

  (** The standard output of the running task: [IO.getStdout]. Unless it has
      been replaced, this is a stream that writes to the standard output of the
      process, one complete write at a time. The output reaches the descriptor
      when C's [stdout] would write it. If standard input and standard output
      are terminals, every read of standard input also flushes it first, where C
      does so only for a read that asks the terminal for input. *)
  val lean_get_stdout : unit -> stream

  (** The standard error of the running task: [IO.getStderr]. Unless it has been
      replaced, this is a stream that writes to the standard error of the
      process, one complete write at a time, and flushes after each write. *)
  val lean_get_stderr : unit -> stream

  (** Replaces the standard input of the running task and returns the old one:
      [IO.setStdin]. The stream moves with the task from one domain to another.
      Other tasks keep their own, except that a synchronous task, and without a
      pool every task, shares the streams of the code that runs it. *)
  val lean_get_set_stdin : stream -> stream

  (** Replaces the standard output of the running task and returns the old one:
      [IO.setStdout]. The stream moves with the task from one domain to another.
      Other tasks keep their own, except that a synchronous task, and without a
      pool every task, shares the streams of the code that runs it. *)
  val lean_get_set_stdout : stream -> stream

  (** Replaces the standard error of the running task and returns the old one:
      [IO.setStderr]. The stream moves with the task from one domain to another.
      Other tasks keep their own, except that a synchronous task, and without a
      pool every task, shares the streams of the code that runs it. *)
  val lean_get_set_stderr : stream -> stream

  (** {1 Handles}

      See [Lean_handle]. *)

  (** Opens the file at a path in an [IO.FS.Mode]: [IO.FS.Handle.mk]. The modes
      are [read], [write], [writeNew], [readWrite] and [append], numbered from
      0, and the file is opened with the flags that C's [fopen] uses. As in
      Lean, a handle in [append] mode is at position 0 until its first write,
      where a stream of C's [fopen] can start at the end of the file. Writes are
      flushed immediately. The handle is closed once a collection has found it
      unreachable, whereas Lean closes it as soon as it is unreachable. *)
  val lean_io_prim_handle_mk : string -> int# -> handle io

  (** Reads from a handle until the given number of bytes has been read or the
      input ends, as C's [fread] does: [IO.FS.Handle.read]. The result is empty
      at the end of the input. As in Lean, a number too large for a byte array
      is an [ENOMEM] error, except on a handle that cannot read, where the error
      is [EBADF] and Lean's is still [ENOMEM]. *)
  val lean_io_prim_handle_read :
    handle -> nativeint_u -> Lean_sarray.Byte_array.t io

  (** Reads the next line from a handle, including its terminator:
      [IO.FS.Handle.getLine]. If the input ends before a terminator, returns the
      rest of the input, which is empty if nothing is left. Invalid UTF-8 is
      replaced by U+FFFD. *)
  val lean_io_prim_handle_get_line : handle -> String.t io

  (** Writes the bytes to a handle and flushes it: [IO.FS.Handle.write]. An
      empty write succeeds even on a handle that cannot write. On a handle that
      can write, it flushes the bytes that a failed write left in the buffer,
      and fails if that flush fails. *)
  val lean_io_prim_handle_write : handle -> Lean_sarray.Byte_array.t -> unit io

  (** Writes the string to a handle and flushes it: [IO.FS.Handle.putStr]. An
      empty write succeeds even on a handle that cannot write. On a handle that
      can write, it flushes the bytes that a failed write left in the buffer,
      and fails if that flush fails. *)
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
  val lean_io_prim_handle_is_tty : handle -> lean_bool

  (** Acquires the file lock ([flock]) of a handle, waiting until it is
      available: [IO.FS.Handle.lock]. The lock is exclusive if the flag is not
      0, and shared otherwise. A dropped handle of this program may hold the
      lock until a collection finds it. The wait therefore collects from time to
      time. *)
  val lean_io_prim_handle_lock : handle -> lean_bool -> unit io

  (** Acquires the file lock ([flock]) of a handle if it is available
      immediately, and returns whether it did so: [IO.FS.Handle.tryLock]. The
      lock is exclusive if the flag is not 0, and shared otherwise. *)
  val lean_io_prim_handle_try_lock : handle -> lean_bool -> bool io

  (** Releases the file lock ([flock]) of a handle: [IO.FS.Handle.unlock]. *)
  val lean_io_prim_handle_unlock : handle -> unit io

  (** {1 Files and directories}

      See [Lean_file_system]. *)

  (** Removes a file: [IO.FS.removeFile]. *)
  val lean_io_remove_file : string -> unit io

  (** Creates a directory: [IO.FS.createDir]. *)
  val lean_io_create_dir : string -> unit io

  (** Removes an empty directory: [IO.FS.removeDir]. *)
  val lean_io_remove_dir : string -> unit io

  (** Renames a file or directory from the first path to the second, replacing
      the target: [IO.FS.rename]. *)
  val lean_io_rename : string -> string -> unit io

  (** Renames a file or directory atomically from the first path to the second,
      failing if the target exists: [IO.FS.renameIfNew]. As in Lean, this fails
      where neither the operating system nor the file system supports such a
      rename. *)
  val lean_io_rename_if_new : string -> string -> unit io

  (** Creates the second path as a hard link to the file at the first:
      [IO.FS.hardLink]. *)
  val lean_io_hard_link : string -> string -> unit io

  (** Sets the permission bits of a file to the given mode:
      [IO.Prim.setAccessRights]. *)
  val lean_chmod : string -> int# -> unit io

  (** The working directory of the process: [IO.currentDir]. *)
  val lean_io_current_dir : unit -> string io

  (** The canonical absolute path of a file, with symbolic links resolved:
      [IO.FS.realPath]. As in Lean, a failure to resolve the path is reported as
      no such file, and a NUL byte in the path as an invalid argument. Invalid
      UTF-8 in the result is replaced by U+FFFD, so the result may not name the
      file. *)
  val lean_io_realpath : string -> string io

  (** The path of the program being run: [IO.appPath]. On Linux it is the target
      of [/proc/self/exe], which has [(deleted)] appended once the file of the
      program has been removed. Elsewhere it is the name that the program was
      started with, without its symbolic links. *)
  val lean_io_app_path : unit -> string io

  (** The metadata of a file, following symbolic links:
      [System.FilePath.metadata]. The times are rounded to the precision of a
      [float]. *)
  val lean_io_metadata : string -> metadata io

  (** The metadata of a file, or of a symbolic link itself:
      [System.FilePath.symlinkMetadata]. The times are rounded to the precision
      of a [float]. *)
  val lean_io_symlink_metadata : string -> metadata io

  (** Creates a new empty file, readable and writable only by its owner, in the
      directory for temporary files: [IO.FS.createTempFile]. Returns a handle
      open for reading and writing the file, and the path of the file. *)
  val lean_io_create_tempfile : unit -> (handle * string) io

  (** Creates a new directory, usable only by its owner, in the directory for
      temporary files, and returns its path: [IO.FS.createTempDir]. *)
  val lean_io_create_tempdir : unit -> string io

  (** {1 Processes}

      See [Lean_process]. *)

  (** The working directory of the process: [IO.Process.getCurrentDir]. *)
  val lean_io_process_get_current_dir : unit -> string io

  (** Changes the working directory of the process:
      [IO.Process.setCurrentDir]. *)
  val lean_io_process_set_current_dir : string -> unit io

  (** The identifier of the process: [IO.Process.getPID]. *)
  val lean_io_process_get_pid : unit -> int#

  (** Waits for a child to exit and returns its exit code:
      [IO.Process.Child.wait]. If a signal ended the child, the code is 128 plus
      the number of the signal. *)
  val lean_io_process_child_wait : stdio_config -> child -> int io

  (** The exit code of a child if it has exited, without waiting:
      [IO.Process.Child.tryWait]. Returns [None] while another task is waiting
      for the child, since that task is the one to collect the exit code. *)
  val lean_io_process_child_try_wait : stdio_config -> child -> int option io

  (** Sends [SIGKILL] to a child if the flag is not 0, and [SIGTERM] otherwise:
      [IO.Process.Child.kill]. A child started with [setsid] is signalled
      together with its process group, even after it has exited. Any other child
      that has exited and been waited for is not signalled. *)
  val lean_io_process_child_kill : stdio_config -> child -> lean_bool -> unit io

  (** The process identifier of a child: [IO.Process.Child.pid]. *)
  val lean_io_process_child_pid : stdio_config -> child -> int#

  (** The standard input of a child, and the child without it:
      [IO.Process.Child.takeStdin]. The result is always [Ok]. The standard
      input is a handle if it is a pipe, and [()] otherwise. For a pipe, the
      caller must keep the returned child and drop the one passed in. The pipe
      is closed, and the child sees the end of its input, once a collection has
      found the handle unreachable. *)
  val lean_io_process_child_take_stdin :
    ('a : any). stdio_config -> child -> (Lean_value.t * child, 'a) result

  (** Ends the program with the given exit code: [IO.Process.exit]. Flushes the
      standard channels and, on the main domain only, runs the functions
      registered with [at_exit]. Does not wait for tasks. *)
  val lean_io_exit : int# -> 'a

  (** Ends the process immediately with the given exit code:
      [IO.Process.forceExit]. As with C's [_Exit], nothing is run or flushed. *)
  val lean_io_force_exit : int# -> 'a

  (** {1 The environment, the clock and initialisation} *)

  (** The value of an environment variable, if it is set: [IO.getEnv]. A name
      that is empty or contains ['='] or a NUL byte has no value. *)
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
      finished, writes the message and the duration of the action to the
      standard error of the task. *)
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
  val lean_io_initializing : unit -> lean_bool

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

  (** Returns the value of an action run when a module is initialised. If the
      action failed, flushes standard output, prints "uncaught exception: "
      followed by the error and ends the program with exit code 1, without
      waiting for tasks, as the [main] function generated by Lean does. This is
      not a function of Lean's runtime: the compiler emits calls to it. *)
  val oxcaml_run_init : Lean_value.t io -> Lean_value.t
end
