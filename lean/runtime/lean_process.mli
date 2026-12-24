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

(** Processes for the Lean runtime: the functions of Lean's [IO.Process], which
    start and wait for child processes and act on this process. *)

(** A Lean [Bool]: see [Lean_prim.lean_bool]. *)
type lean_bool := Lean_prim.lean_bool

(** The working directory of the process: [IO.Process.getCurrentDir]. *)
val lean_io_process_get_current_dir : unit -> string Lean_io_error.io

(** Changes the working directory of the process: [IO.Process.setCurrentDir]. *)
val lean_io_process_set_current_dir : string -> unit Lean_io_error.io

(** The identifier of the process: [IO.Process.getPID]. *)
val lean_io_process_get_pid : unit -> int#

(** Lean's [IO.Process.StdioConfig]: how each standard stream of a child is
    connected ([piped], [inherit] or [null], numbered from 0). *)
type stdio_config

(** A child process, with its identifier and, once the child has exited and
    been waited for, its exit code. Several tasks may wait for the same child.
*)
type process

(** Lean's [IO.Process.Child], which Lean code reads. *)
type child = private
  { child_stdin : Lean_value.t;
    child_stdout : Lean_value.t;
    child_stderr : Lean_value.t;
    process : process
  }

(** After this is called, starting a process leaves the handling of [SIGPIPE]
    and [SIGCHLD] unchanged. Until then, each start sets [SIGPIPE] to be
    ignored, as Lean does when a program starts, and [SIGCHLD] to its default
    action, so that a program started with that signal ignored can wait for its
    children. *)
val keep_signals : unit -> unit

(** Starts a process. For [Lean_runtime], which reads the arguments from Lean's
    [IO.Process.SpawnArgs]. *)
val spawn :
  stdio_config ->
  cmd:String.t ->
  args:String.t list ->
  cwd:String.t option ->
  env:(String.t * String.t option) list ->
  inherit_env:bool ->
  setsid:bool ->
  child Lean_io_error.io

(** Waits for a child to exit and returns its exit code:
    [IO.Process.Child.wait]. If a signal ended the child, the code is 128 plus
    the number of the signal. *)
val lean_io_process_child_wait : stdio_config -> child -> int Lean_io_error.io

(** The exit code of a child if it has exited, without waiting:
    [IO.Process.Child.tryWait]. Returns [None] while another task is waiting for
    the child, since that task is the one to collect the exit code. *)
val lean_io_process_child_try_wait :
  stdio_config -> child -> int option Lean_io_error.io

(** Sends [SIGKILL] to a child if the flag is not 0, and [SIGTERM] otherwise:
    [IO.Process.Child.kill]. A child started with [setsid] is signalled together
    with its process group, even after it has exited. Any other child that has
    exited and been waited for is not signalled. *)
val lean_io_process_child_kill :
  stdio_config -> child -> lean_bool -> unit Lean_io_error.io

(** The process identifier of a child: [IO.Process.Child.pid]. *)
val lean_io_process_child_pid : stdio_config -> child -> int#

(** The standard input of a child, and the child without it:
    [IO.Process.Child.takeStdin]. The standard input is a handle if it is a
    pipe, and [()] otherwise. For a pipe, the caller must keep the returned
    child and drop the one passed in. The pipe is closed, and the child sees the
    end of its input, once a collection has found the handle unreachable. *)
val lean_io_process_child_take_stdin :
  ('a : any). stdio_config -> child -> (Lean_value.t * child, 'a) result

(** Ends the program with the given exit code: [IO.Process.exit]. Flushes the
    standard channels and, on the main domain only, runs the functions
    registered with [at_exit]. Does not wait for tasks. *)
val lean_io_exit : int# -> 'a

(** Ends the process immediately with the given exit code:
    [IO.Process.forceExit]. As with C's [_Exit], nothing is run or flushed. *)
val lean_io_force_exit : int# -> 'a
