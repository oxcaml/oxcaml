(*= OxCaml-Written-By: ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

(** The functions of [Lean_io] that Lean code calls. [Lean_io] and
    [Lean_runtime] include this signature. *)

module type S = sig
  (** The result of an [IO] action: see [Lean_io.io]. *)
  type 'a io

  type stream := Lean_stream.stream

  type handle := Lean_handle.handle

  type metadata := Lean_file_system.metadata

  type stdio_config := Lean_process.stdio_config

  type child := Lean_process.child

  (** {1 Streams}

      See [Lean_stream]. *)

  val lean_get_stdin : unit -> stream

  val lean_get_stdout : unit -> stream

  val lean_get_stderr : unit -> stream

  val lean_get_set_stdin : stream -> stream

  val lean_get_set_stdout : stream -> stream

  val lean_get_set_stderr : stream -> stream

  (** {1 Handles}

      See [Lean_handle]. *)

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

  val lean_io_current_dir : unit -> string io

  val lean_io_realpath : string -> string io

  val lean_io_app_path : unit -> string io

  val lean_io_metadata : string -> metadata io

  val lean_io_symlink_metadata : string -> metadata io

  val lean_io_create_tempfile : unit -> (handle * string) io

  val lean_io_create_tempdir : unit -> string io

  (** {1 Processes}

      See [Lean_process]. *)

  val lean_io_process_get_current_dir : unit -> string io

  val lean_io_process_set_current_dir : string -> unit io

  val lean_io_process_get_pid : unit -> int#

  val lean_io_process_child_wait : stdio_config -> child -> int io

  val lean_io_process_child_try_wait : stdio_config -> child -> int option io

  val lean_io_process_child_kill : stdio_config -> child -> int# -> unit io

  val lean_io_process_child_pid : stdio_config -> child -> int#

  val lean_io_process_child_take_stdin :
    ('a : any). stdio_config -> child -> (Lean_value.t * child, 'a) result

  val lean_io_exit : int# -> 'a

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

  (** Returns the value of an action run when a module is initialised. If the
      action failed, flushes standard output, prints "uncaught exception: "
      followed by the error and ends the program with exit code 1, without
      waiting for tasks, as the [main] function generated by Lean does. This is
      not a function of Lean's runtime: the compiler emits calls to it. *)
  val oxcaml_run_init : Lean_value.t io -> Lean_value.t
end
