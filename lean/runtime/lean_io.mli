(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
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

(** Input and output and processes for the Lean runtime. The functions that Lean
    code calls are declared in [Lean_io_intf]. [Lean_runtime] includes them and
    describes how they are called. An [IO] action returns [Ok result] or
    [Error error], which has the same layout as Lean's [EST.Out].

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

type stream = Lean_stream.stream =
  { flush : unit -> unit io;
    read : nativeint -> unit -> Lean_sarray.Byte_array.t io;
    write : Lean_sarray.Byte_array.t -> unit -> unit io;
    get_line : unit -> string io;
    put_str : string -> unit -> unit io;
    is_tty : unit -> bool
  }

(** {1 Handles}

    See [Lean_handle]. *)

type handle = Lean_handle.handle

(** {1 Files and directories}

    See [Lean_file_system]. *)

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

(** {1 Processes}

    See [Lean_process]. *)

type stdio_config = Lean_process.stdio_config

type process = Lean_process.process

type child = Lean_process.child = private
  { child_stdin : Lean_value.t;
    child_stdout : Lean_value.t;
    child_stderr : Lean_value.t;
    process : process
  }

(** {1 The functions called by Lean code} *)

include Lean_io_intf.S with type 'a io := 'a io

(** {1 Functions used by the rest of the runtime}

    See [Lean_stream], [Lean_file_system] and [Lean_process]. *)

val make_valid_utf_8 : string -> string

val read_dir_entries : string -> (string * string) list io

val keep_signals : unit -> unit

val spawn :
  stdio_config ->
  cmd:String.t ->
  args:String.t list ->
  cwd:String.t option ->
  env:(String.t * String.t option) list ->
  inherit_env:bool ->
  setsid:bool ->
  child io
