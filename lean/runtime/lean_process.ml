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

open Lean_io_error

external untag : int -> int# = "%untag_int"

external tag : int# -> int = "%tag_int"

(* Child processes: Lean's [IO.Process.StdioConfig], whose fields are each
   [piped], [inherit] or [null], and [IO.Process.Child], with the process stored
   after the three fields that Lean sees. In those fields, a stream that is not
   [piped] is [()].

   When tasks run where they are created (before [lean_init_task_manager], or
   without parallelism: see [Lean_task]), [IO.Process.output] reads standard
   output to the end before standard error. A child that fills the pipe of its
   standard error first (about 64KiB) therefore waits indefinitely. *)

type stdio_config =
  { stdin_mode : int#;
    stdout_mode : int#;
    stderr_mode : int#
  }

(* Lean's [IO.Process.Stdio]: how a standard stream of a child is connected. *)
type stdio =
  | Piped
  | Inherit
  | Null

let stdio_of_int mode =
  match tag mode with
  | 0 -> Piped
  | 1 -> Inherit
  | 2 -> Null
  | _ -> invalid_arg "Lean_process.stdio_of_int"

(* Several tasks may wait for a child. Only one of them can be told by the
   system that the child has exited, so the first task to wait asks the system
   ([reaping]) and the others wait for that task, reading the fields with [lock]
   held. The exit status of the child is only ever collected with [lock] held,
   which [lean_io_process_child_kill] also holds. Until the status is collected,
   the identifier of the child is not given to another process.

   As in Lean, the process is an external object, which [Lean_copy] and
   [Lean_share_common] do not enter ([Lean_mark.external_object]). The child
   that contains it is a constructor, as in Lean. *)
type process =
  { pid : int;
    group : bool;
    mutable exit_code : int option;
    mutable reaping : bool;
    lock : Mutex.t;
    reaped : Condition.t
  }

type child =
  { child_stdin : Lean_value.t;
    child_stdout : Lean_value.t;
    child_stderr : Lean_value.t;
    process : process
  }

let is_env_var_name name =
  not (String.equal name "" || String.contains name '=')

(* The environment of the child, starting from that of this process if
   [from_parent], with [changes] applied in order. As in Lean, an entry of this
   process that has no [=] is left out. A change applies to the first entry with
   its name: a new value replaces the old one in place, or is added at the end
   if there is no such entry, and an unset variable loses that entry only. *)
let child_environment ~from_parent changes =
  let split entry =
    Option.map
      (fun i ->
        ( String.sub entry 0 i,
          String.sub entry (i + 1) (String.length entry - i - 1) ))
      (String.index_opt entry '=')
  in
  let base =
    if from_parent
    then List.filter_map split (Array.to_list (Unix.environment ()))
    else []
  in
  let rec change name value = function
    | [] -> ( match value with Some v -> [name, v] | None -> [])
    | (n, _) :: rest when String.equal n name -> (
      match value with Some v -> (name, v) :: rest | None -> rest)
    | var :: rest -> var :: change name value rest
  in
  let vars =
    List.fold_left
      (fun vars (name, value) ->
        if is_env_var_name name then change name value vars else vars)
      base changes
  in
  Array.of_list (List.map (fun (n, v) -> n ^ "=" ^ v) vars)

(* Starts the child, whose standard streams are [fds], and returns its process
   identifier. Raises [Unix_error] if the child could not be created or could
   not run the command. See [lean_process_stubs.c]. The child cannot be created
   with [Unix.fork], which fails once other domains exist. *)
external spawn_process :
  string ->
  string array ->
  string array option ->
  string option ->
  Unix.file_descr array ->
  bool ->
  int = "lean_spawn_process_bytecode" "lean_spawn_process"

let rec waitpid flags pid =
  try Unix.waitpid flags pid
  with Unix.Unix_error (EINTR, _, _) -> waitpid flags pid

(* As in Lean, the error is about the working directory if that is not a
   directory, and about the command otherwise. *)
let spawn_error ~cmd ~cwd error =
  let cwd_error =
    match cwd with
    | None -> None
    | Some dir -> (
      match (Unix.stat dir).st_kind with
      | S_DIR -> None
      | S_REG | S_CHR | S_BLK | S_LNK | S_FIFO | S_SOCK ->
        Some (dir, Unix.ENOTDIR)
      | exception Unix.Unix_error (e, _, _) -> Some (dir, e))
  in
  match cwd_error with
  | Some (dir, e) -> decode_unix_error ~file:dir e
  | None -> decode_unix_error ~file:cmd error

let close_noerr fd = try Unix.close fd with Unix.Unix_error _ -> ()

(* The parent's end of a pipe to or from stream [i] of a child, as a handle, or
   [()] if the stream is not piped. *)
let parent_stream i fd =
  Lean_value.unsafe_from_obj
    (match fd with
    | None -> Obj.repr ()
    | Some fd when i = 0 -> Obj.repr (Lean_handle.pipe_to_child fd)
    | Some fd -> Obj.repr (Lean_handle.pipe_from_child fd))

(* The platform's number for the signal. *)
let signal_code signal =
  match Sys.signal_to_int signal with
  | code -> code
  | exception Invalid_argument _ -> signal

(* As in Lean, a child killed by a signal exits with 128 plus its code. *)
let exit_code (status : Unix.process_status) =
  match status with
  | WEXITED code -> code
  | WSIGNALED signal | WSTOPPED signal -> 128 + signal_code signal

(* The exit code of the child if it has exited, unless a task is waiting for the
   child, in which case that task is the one to find out. Called with the lock
   of [process] held. *)
let exit_code_now process =
  match process.exit_code with
  | Some _ as code -> code
  | None when process.reaping -> None
  | None -> (
    match waitpid [WNOHANG] process.pid with
    | 0, _ -> None
    | _, status ->
      let code = exit_code status in
      process.exit_code <- Some code;
      Some code)

(* The children whose exit codes are not known to have been collected. Lean's
   event loop collects the exit code of a child when it exits, whether or not
   anything waits for it. Here the exit codes of the children that have exited
   are collected whenever a child is started or waited for, so that a child that
   nobody waits for does not remain a zombie indefinitely. The code is kept in
   [process] for anyone who asks later. Only these children are queried, one by
   one, since the process may have other children that do not belong to the
   runtime. When both locks are held, [children_lock] is always taken before the
   lock of a [process]. *)
let children : process list ref = ref []

let children_lock = Mutex.create ()

let reap_children () =
  let running process =
    match Mutex.protect process.lock (fun () -> exit_code_now process) with
    | None -> true
    | Some _ -> false
    | exception Unix.Unix_error _ -> false
  in
  Mutex.protect children_lock (fun () ->
      children := List.filter running !children)

let new_process ~pid ~group =
  let process =
    Lean_mark.external_object
      { pid;
        group;
        exit_code = None;
        reaping = false;
        lock = Mutex.create ();
        reaped = Condition.create ()
      }
  in
  Mutex.protect children_lock (fun () -> children := process :: !children);
  process

(* Held while the pipes of a child are created, and again while a child is
   created. Where a pipe cannot be created with its ends already marked to be
   closed on [exec], a child created by another domain in between would inherit
   them, and the reader of the pipe would wait for that child too. The lock is
   not held between the two, when standard output may be flushed. The flush
   waits while the reader of standard output does not read, and that reader may
   itself be waiting for a child that another task has yet to start. *)
let spawn_lock = Mutex.create ()

(* Whether the program is a host that keeps its own handling of [SIGPIPE]. *)
let host_keeps_signals = Atomic.make false

let keep_signals () = Atomic.set host_keeps_signals true

(* Lean ignores [SIGPIPE] when a program starts, so that writing to a child that
   has exited is an error rather than the end of the program. Lean's event loop
   also handles [SIGCHLD]. A program started with that signal ignored could not
   otherwise wait for its children, since the system then discards their exit
   statuses. The default action has the same effect here. The initialisers of
   Lean modules run before [Lean_program.start], and may start children too. *)
let set_signals () =
  if not (Atomic.get host_keeps_signals)
  then (
    Sys.Safe.set_signal Sys.sigpipe Signal_ignore;
    Sys.Safe.set_signal Sys.sigchld Signal_default)

(* A standard stream of a child that is being started. [child_fd] becomes the
   stream in the child. [owned] is whether [child_fd] was opened for the child,
   in which case this process closes it once the child exists. [parent_fd] is
   the end that this process keeps of a pipe to or from the child. *)
type child_stream =
  { child_fd : Unix.file_descr;
    owned : bool;
    parent_fd : Unix.file_descr option
  }

(* The child could not be created, or could not run the command. *)
exception Exec_failed of Unix.error

(* Opens stream [i] of a child. There is a pipe for each piped stream. The child
   reads from the first end of the pipe for its standard input, and writes to
   the second end of the others. *)
let open_child_stream i (mode : stdio) =
  match mode with
  | Piped ->
    let read, write = Unix.pipe ~cloexec:true () in
    if i = 0
    then { child_fd = read; owned = true; parent_fd = Some write }
    else { child_fd = write; owned = true; parent_fd = Some read }
  | Inherit ->
    let child_fd = [| Unix.stdin; Unix.stdout; Unix.stderr |].(i) in
    { child_fd; owned = false; parent_fd = None }
  | Null -> (
    (* As libuv does, the null device is opened for reading as standard input,
       and for reading and writing otherwise. Lean reports a failure to open it
       as a failure to run the command. *)
    let access = if i = 0 then Unix.O_RDONLY else Unix.O_RDWR in
    match Unix.openfile "/dev/null" [O_CLOEXEC; access] 0 with
    | child_fd -> { child_fd; owned = true; parent_fd = None }
    | exception Unix.Unix_error (error, _, _) -> raise (Exec_failed error))

let close_child_end stream = if stream.owned then close_noerr stream.child_fd

let close_child_stream stream =
  close_child_end stream;
  Option.iter close_noerr stream.parent_fd

(* Opens the standard streams of a child. As in Lean, the pipes are created
   first, [after_pipes] then runs, and the null devices are opened last. If no
   descriptor is free, the error is therefore that of the first pipe, which does
   not name the command. Leaves no descriptor open if a stream cannot be opened.
   [spawn_lock] is held only while the pipes are created. A null device is
   marked to be closed on [exec] as it is opened. *)
let open_child_streams stdio ~after_pipes =
  let streams = Array.map (fun (_ : stdio) -> None) stdio in
  let open_streams ~piped =
    Array.iteri
      (fun i (mode : stdio) ->
        let is_piped =
          match mode with Piped -> true | Inherit | Null -> false
        in
        if Bool.equal is_piped piped
        then streams.(i) <- Some (open_child_stream i mode))
      stdio
  in
  match
    Mutex.protect spawn_lock (fun () -> open_streams ~piped:true);
    after_pipes ();
    open_streams ~piped:false
  with
  | () -> Array.map Option.get streams
  | exception exn ->
    Array.iter (Option.iter close_child_stream) streams;
    raise exn

let spawn config ~cmd ~args ~cwd ~env ~inherit_env ~setsid : child io =
  let strings =
    (cmd :: args) @ Option.to_list cwd
    @ List.concat_map (fun (n, v) -> n :: Option.to_list v) env
  in
  without_nul strings @@ fun () ->
  let stdin_mode = stdio_of_int config.stdin_mode in
  let stdio =
    [| stdin_mode;
       stdio_of_int config.stdout_mode;
       stdio_of_int config.stderr_mode
    |]
  in
  let argv = Array.of_list (cmd :: args) in
  let env =
    if inherit_env && List.is_empty env
    then None
    else Some (child_environment ~from_parent:inherit_env env)
  in
  (* As in Lean, standard output is flushed if the child inherits standard
     input, once the pipes exist. A failure to flush (on a full device, or a
     full non-blocking pipe) is ignored. *)
  let after_pipes () =
    match stdin_mode with
    | Inherit -> Lean_stream.flush_stdout ()
    | Piped | Null -> ()
  in
  (* Returns the process identifier of the child and the ends of its pipes that
     this process keeps. Leaves no descriptor open if it fails. *)
  let start () =
    let streams = open_child_streams stdio ~after_pipes in
    let fds = Array.map (fun stream -> stream.child_fd) streams in
    let exec () =
      try
        Mutex.protect spawn_lock (fun () ->
            spawn_process cmd argv env cwd fds setsid)
      with Unix.Unix_error (error, _, _) -> raise (Exec_failed error)
    in
    match exec () with
    | pid ->
      Array.iter close_child_end streams;
      pid, Array.map (fun stream -> stream.parent_fd) streams
    | exception exn ->
      Array.iter close_child_stream streams;
      raise exn
  in
  (* A file that is open for writing cannot be executed ([ETXTBSY]). The command
     may be a file that the program has written through a handle that it has
     dropped, and that a minor collection can no longer find. *)
  let start () =
    try start ()
    with Exec_failed error when is_text_busy error ->
      Lean_handle.close_unreachable ();
      start ()
  in
  let out_of_files = function
    | Exec_failed (EMFILE | ENFILE) -> true
    | exn -> is_out_of_files exn
  in
  set_signals ();
  reap_children ();
  (* The child, or a program that it starts, may execute a file that the program
     has just written. *)
  Lean_handle.close_young ();
  match Lean_handle.retry_out_of_files ~out_of_files start with
  | pid, parent_fds ->
    Ok
      { child_stdin = parent_stream 0 parent_fds.(0);
        child_stdout = parent_stream 1 parent_fds.(1);
        child_stderr = parent_stream 2 parent_fds.(2);
        process = new_process ~pid ~group:setsid
      }
  | exception Exec_failed ENOMEM -> Error (decode_unix_error ENOMEM)
  | exception Exec_failed error -> Error (spawn_error ~cmd ~cwd error)
  | exception Unix.Unix_error (error, _, _) -> Error (decode_unix_error error)

(* Whether the child has exited, waiting for it to exit if [block], without
   collecting its exit status (see [lean_process_stubs.c]). *)
external exited : int -> block:bool -> bool = "lean_child_exited"

(* Waits for the child to exit, without collecting its exit status. The child
   may be waiting for the end of an input that the program writes, or for a file
   lock, which Lean would have closed or released when the handle was dropped.
   While an open handle may be awaited ([Lean_handle.awaited]), this function
   therefore collects from time to time, with the interval doubling each time up
   to [Lean_handle.longest_wait], to close the unreachable handles. *)
let wait_for_exit pid =
  let rec poll ~delay ~until_collection ~interval =
    if not (exited ~block:false pid)
    then
      if not (Lean_handle.awaited ())
      then ignore (exited ~block:true pid : bool)
      else if until_collection <= 0.
      then (
        Lean_handle.close_unreachable_if_due ();
        poll ~delay ~until_collection:interval
          ~interval:(Float.min Lean_handle.longest_wait (2. *. interval)))
      else (
        Unix.sleepf delay;
        poll
          ~delay:(Float.min 0.02 (1.5 *. delay))
          ~until_collection:(until_collection -. delay)
          ~interval)
  in
  if Lean_handle.awaited ()
  then poll ~delay:0.001 ~until_collection:0. ~interval:0.01
  else ignore (exited ~block:true pid : bool)

(* Called with the lock of [process] held. The lock is released while this
   function waits for the child itself, and taken again to collect its exit
   status. *)
let rec wait_for_code process =
  match process.exit_code with
  | Some code -> code
  | None when process.reaping ->
    Condition.wait process.reaped process.lock;
    wait_for_code process
  | None -> (
    process.reaping <- true;
    Mutex.unlock process.lock;
    let result =
      match wait_for_exit process.pid with
      | () -> Ok ()
      | exception exn -> Error exn
    in
    Mutex.lock process.lock;
    process.reaping <- false;
    Condition.broadcast process.reaped;
    match result with
    | Ok () -> (
      match exit_code_now process with
      | Some code -> code
      | None -> wait_for_code process)
    | Error exn -> raise exn)

(* The child keeps its pipes open while this function waits, since the wait may
   collect (see [Lean_handle.using]). *)
let lean_io_process_child_wait (_ : stdio_config) child : int io =
  let process = child.process in
  Lean_handle.using child (fun () ->
      protect (fun () ->
          reap_children ();
          Mutex.protect process.lock (fun () -> wait_for_code process)))

(* While a task waits for the child, that task is the one to find out that the
   child has exited. A program may call this function repeatedly until the child
   has exited, and the child may be waiting for a handle to be closed, as
   described for [wait_for_exit]. This function therefore collects too, at a
   bounded rate. *)
let lean_io_process_child_try_wait (_ : stdio_config) child : int option io =
  let process = child.process in
  Lean_handle.using child (fun () ->
      protect (fun () ->
          if Lean_handle.awaited ()
          then Lean_handle.close_unreachable_if_due ();
          reap_children ();
          Mutex.protect process.lock (fun () -> exit_code_now process)))

let lean_io_process_child_kill (_ : stdio_config) child force : unit io =
  let process = child.process in
  let signal = if tag force <> 0 then Sys.sigkill else Sys.sigterm in
  (* With the lock held, the exit status cannot be collected concurrently. Once
     it has been collected, the identifier of the child may belong to another
     process. *)
  Mutex.protect process.lock (fun () ->
      match process.group, process.exit_code with
      | false, Some _ -> Ok ()
      | group, _ -> (
        let pid = if group then -process.pid else process.pid in
        match Unix.kill pid signal with
        | () -> Ok ()
        | exception Unix.Unix_error (ESRCH, _, _) -> Ok ()
        | exception Unix.Unix_error (error, _, _) ->
          Error (decode_unix_error error)))

let lean_io_process_child_pid (_ : stdio_config) child = untag child.process.pid

(* For a pipe, the caller has to keep [rest], the child without its standard
   input, and drop [child], which holds its handle. Once the handle is
   unreachable, the pipe is closed and the child sees the end of its input. If
   this function were inlined, the compiler could read the other fields from
   [child] instead of [rest], keeping [child] and the pipe alive. The test
   Childinput waits for a child that reads its input to the end. *)
let[@inline never] lean_io_process_child_take_stdin (_ : stdio_config) child =
  let rest =
    Sys.opaque_identity
      { child with child_stdin = Lean_value.unsafe_from_obj (Obj.repr ()) }
  in
  Ok (child.child_stdin, rest)

let lean_io_process_get_current_dir () = Lean_file_system.lean_io_current_dir ()

let lean_io_process_set_current_dir path =
  without_nul [path] @@ fun () -> protect ~file:path (fun () -> Unix.chdir path)

let lean_io_process_get_pid () = untag (Unix.getpid ())

let lean_io_exit code = Lean_exit.exit_now (tag code)

(* Lean's [IO.Process.forceExit] is C's [_Exit]. It runs, flushes and frees
   nothing. It therefore cannot race with another domain that is ending the
   process, and does not claim the end of the process ([Lean_exit.exit_now]). *)
let lean_io_force_exit code = Unix._exit (tag code)
