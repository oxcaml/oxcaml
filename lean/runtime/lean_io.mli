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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

(** Lean's [IO.Error], with the same constructors in the same order. Lean code
    reads values of this type, and [Lean_runtime] creates them. The arguments of
    a constructor are the fields [filename], [details] and [osCode] of Lean's
    constructor, as far as it has them. They are in the order in which Lean
    stores them, which puts the code last. The argument of [User_error] is its
    message. *)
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

(** The result of an [IO] action: [Ok] with its value, or [Error] with Lean's
    [IO.Error]. *)
type 'a io = 'a Lean_io_error.io

(** {1 Streams}

    See [Lean_stream]. *)

(** Lean's [IO.FS.Stream], with the same fields in the same order. Lean code
    creates and reads values of this type. Each field is an action, or a
    function that returns one. An action here is a closure, whose last parameter
    takes the place of Lean's world. The runtime passes [()] for it, and
    compiled Lean code passes the closure of an erased value, so a field must
    not use that argument. The argument of [read] is a [USize]: the largest
    number of bytes to read. *)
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

(** Lean's [IO.FS.Handle]. Lean closes a handle as soon as it is unreachable.
    This runtime closes it once a collection has found it unreachable. *)
type handle = Lean_handle.handle

(** {1 Files and directories}

    See [Lean_file_system]. *)

(** Lean's [IO.FS.SystemTime], which Lean code reads: a time as the whole
    seconds since the start of 1970 (UTC) and the nanoseconds after them. *)
type system_time = Lean_file_system.system_time = private
  { sec : Lean_nat.lean_int;
    nsec : int#
  }

(** Lean's [IO.FS.Metadata], which Lean code reads: the times of last access and
    modification, the size in bytes, the number of hard links and the
    [IO.FS.FileType] ([dir], [file], [symlink] or [other], numbered from 0). *)
type metadata = Lean_file_system.metadata = private
  { accessed : system_time;
    modified : system_time;
    byte_size : int64_u;
    num_links : int64_u;
    file_type : int#
  }

(** {1 Processes}

    See [Lean_process]. *)

(** Lean's [IO.Process.StdioConfig]: how each standard stream of a child is
    connected ([piped], [inherit] or [null], numbered from 0). *)
type stdio_config = Lean_process.stdio_config

(** A child process, with its identifier and, once the child has exited and been
    waited for, its exit code. Several tasks may wait for the same child. Lean
    code does not see values of this type. *)
type process = Lean_process.process

(** Lean's [IO.Process.Child], which Lean code reads. [child_stdin],
    [child_stdout] and [child_stderr] are the three fields that Lean sees: each
    is a [handle] if the stream is piped, and [()] otherwise. [process] is
    stored after them. *)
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

(** Converts bytes from outside the program to a valid UTF-8 string in the same
    way as Lean's [lean_mk_string_from_bytes]. Each invalid sequence, consisting
    of a byte that does not start a character and the continuation bytes after
    it, is replaced by U+FFFD. [Lean_program] converts the arguments of the
    program with it. *)
val make_valid_utf_8 : string -> string

(** The entries of a directory other than [.] and [..], as pairs of the path of
    the directory and the name of the entry, in the order in which the system
    returns them. As in Lean, invalid UTF-8 in a name is replaced by U+FFFD, so
    two entries can have the same name. For [Lean_runtime], which makes Lean's
    array of them. *)
val read_dir_entries : string -> (string * string) list io

(** After this is called, starting a process leaves the handling of [SIGPIPE]
    and [SIGCHLD] unchanged. Until then, each start sets [SIGPIPE] to be ignored
    and [SIGCHLD] to its default action, as [Lean_program.start] does. Called by
    [Lean_program.start_in_host]. *)
val keep_signals : unit -> unit

(** Starts a process and returns the child. The first argument tells how each
    standard stream of the child is connected. The child has a handle for each
    stream that is piped.
    - [cmd] is the command, found as C's [execvp] finds it, and [args] are its
      arguments.
    - [cwd] is the working directory of the child. Without it, the child starts
      in the working directory of this process.
    - [env] is a list of changes to the environment, applied in order: [Some]
      sets a variable and [None] unsets it. A change is ignored if its name is
      empty or contains ['=']. The changes are made to a copy of the environment
      of this process if [inherit_env], and to an empty environment otherwise.
    - [setsid] makes the child the leader of a new session.

    The result is an error if the child cannot be created or cannot run the
    command, or if one of the strings contains a NUL byte. For [Lean_runtime],
    which reads the arguments from Lean's [IO.Process.SpawnArgs]. *)
val spawn :
  stdio_config ->
  cmd:String.t ->
  args:String.t list ->
  cwd:String.t option ->
  env:(String.t * String.t option) list ->
  inherit_env:bool ->
  setsid:bool ->
  child io
