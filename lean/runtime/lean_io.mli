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

type 'a io = ('a, io_error) result

(** Bytes from outside the program as a valid UTF-8 string, as Lean's
    [lean_mk_string_from_bytes] makes one: each invalid sequence, a byte that
    does not start a character and the continuation bytes after it, becomes
    U+FFFD. *)
val make_valid_utf_8 : string -> string

val lean_st_mk_ref : Obj.t -> Lean_ref.t

val lean_st_ref_get : Lean_ref.t -> Obj.t

val lean_st_ref_put : Lean_ref.t -> Obj.t -> unit

val lean_st_ref_take : Lean_ref.t -> Obj.t

val lean_st_ref_ptr_eq : Lean_ref.t -> Lean_ref.t -> int#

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

val lean_get_stdin : unit -> stream

val lean_get_stdout : unit -> stream

val lean_get_stderr : unit -> stream

val lean_get_set_stdin : stream -> stream

val lean_get_set_stdout : stream -> stream

val lean_get_set_stderr : stream -> stream

(** An [IO.FS.Handle]. *)
type handle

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

val lean_io_remove_file : string -> unit io

val lean_io_create_dir : string -> unit io

val lean_io_remove_dir : string -> unit io

val lean_io_rename : string -> string -> unit io

val lean_io_rename_if_new : string -> string -> unit io

val lean_io_hard_link : string -> string -> unit io

val lean_chmod : string -> int# -> unit io

(** The entries of a directory, each with its path. For [Lean_runtime]. *)
val read_dir_entries : string -> (string * string) list io

val lean_io_current_dir : unit -> string io

val lean_io_realpath : string -> string io

val lean_io_app_path : unit -> string io

(** Lean's [IO.FS.SystemTime] and [IO.FS.Metadata], which Lean code reads. *)
type system_time = private
  { sec : Lean_nat.lean_int;
    nsec : int#
  }

type metadata = private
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

val lean_io_getenv : string -> String.t option

val lean_io_mono_nanos_now : unit -> Lean_nat.nat

val lean_io_mono_ms_now : unit -> Lean_nat.nat

val lean_io_get_random_bytes : nativeint_u -> Lean_sarray.Byte_array.t io

val lean_dbg_sleep : int# -> (unit -> 'a) -> 'a

val lean_io_timeit : string -> (unit -> 'a io) -> 'a io

val lean_io_allocprof : string -> (unit -> 'a io) -> 'a io

val lean_io_mark_end_initialization : unit -> unit

val lean_io_initializing : unit -> int#

val lean_io_get_num_heartbeats : unit -> Lean_nat.nat

val lean_io_set_heartbeats : Lean_nat.nat -> unit

val lean_io_process_get_current_dir : unit -> string io

val lean_io_process_set_current_dir : string -> unit io

val lean_io_process_get_pid : unit -> int#

val lean_io_get_tid : unit -> int64_u

type stdio_config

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

val lean_io_process_child_wait : stdio_config -> child -> int io

val lean_io_process_child_try_wait : stdio_config -> child -> int option io

val lean_io_process_child_kill : stdio_config -> child -> int# -> unit io

val lean_io_process_child_pid : stdio_config -> child -> int#

val lean_io_process_child_take_stdin :
  ('a : any). stdio_config -> child -> (Obj.t * child, 'a) result

val lean_io_exit : int# -> 'a

val lean_io_force_exit : int# -> 'a

val lean_init_task_manager : unit -> unit

val lean_finalize_task_manager : unit -> unit

val lean_task_pure : 'a -> 'a Lean_task.t

val lean_task_spawn : (unit -> 'a) -> Lean_nat.nat -> 'a Lean_task.t

val lean_task_get : 'a Lean_task.t -> 'a

val lean_task_get_own : 'a Lean_task.t -> 'a

val lean_task_map :
  ('a -> 'b) -> 'a Lean_task.t -> Lean_nat.nat -> int# -> 'b Lean_task.t

val lean_task_bind :
  'a Lean_task.t ->
  ('a -> 'b Lean_task.t) -> Lean_nat.nat -> int# -> 'b Lean_task.t

val lean_io_as_task : (unit -> 'a) -> Lean_nat.nat -> 'a Lean_task.t

val lean_io_map_task :
  ('a -> unit -> 'b) ->
  'a Lean_task.t -> Lean_nat.nat -> int# -> 'b Lean_task.t

val lean_io_bind_task :
  'a Lean_task.t ->
  ('a -> unit -> 'b Lean_task.t) -> Lean_nat.nat -> int# -> 'b Lean_task.t

val lean_io_wait : 'a Lean_task.t -> 'a

val lean_io_wait_any : 'a Lean_task.t list -> 'a

val lean_io_cancel : 'a Lean_task.t -> unit

val lean_io_get_task_state : 'a Lean_task.t -> int#

val lean_io_promise_new : unit -> 'a Lean_task.promise

val lean_io_promise_resolve : 'a -> 'a Lean_task.promise -> unit

val lean_io_promise_result_opt :
  'a Lean_task.promise -> 'a option Lean_task.t

val lean_io_check_canceled : unit -> int#

val oxcaml_mark_persistent : Obj.t -> Obj.t

val oxcaml_run_init : Obj.t io -> Obj.t
