(** For each Merlin server instance, the test wrapper writes its status to
    DIR/launches/PID and strace writes one DIR/traces/merlin.PID.TID per task.
    This file waits for each server to report a successful exit and examines the
    strace to assert that all disk reads happen through [Merlin_workspace.Io].

    A disk read is determined to be through [Merlin_workspace.Io] if it is
    between markers that are emitted by [Merlin_workspace.Self_check]. Disk
    reads by subprocesses like ppxes and reads of files in the [TMPDIR] are
    allowed as well. *)

let read_lines file = In_channel.with_open_bin file In_channel.input_lines

module Marker = Merlin_workspace.Self_check.Marker

module Event = struct
  type t =
    | Exec_server
    | Marker of Marker.t
    | Cwd of string
    | Read of string
    | Thread of int
    | Exit
    | Other

  let suffix s i = String.sub s i (String.length s - i)

  (* The first quoted argument, still escaped as printed by strace, and
     the rest of the line. An escaped quote doesn't end the path. *)
  let path_and_rest line =
    let rec scan start i =
      if i >= String.length line then None
      else
        match line.[i] with
        | '\\' -> scan start (i + 2)
        | '"' -> Some (String.sub line start (i - start), suffix line (i + 1))
        | _ -> scan start (i + 1)
    in
    match String.index_opt line '"' with
    | None -> None
    | Some i -> scan (i + 1) (i + 1)

  (* Accept both ordinary flag arguments and structs such as
     openat2's [{flags=O_WRONLY|O_CREAT, mode=0666}]. *)
  let has_flag flag s =
    let separate = function
      | '|' | '=' | ',' | ')' | '}' -> ' '
      | c -> c
    in
    List.mem flag (String.split_on_char ' ' (String.map separate s))

  (* Only the argument after the path contains the open flags. *)
  let is_write_only rest =
    match String.split_on_char ' ' rest with
    | _ :: flags :: _ -> has_flag "O_WRONLY" flags
    | [] | [ _ ] -> false

  let clone line =
    match String.rindex_opt line '=' with
    | Some i when has_flag "CLONE_THREAD" line -> (
      match int_of_string_opt (String.trim (suffix line (i + 1))) with
      | Some tid -> Thread tid
      | None -> Other)
    | Some _ | None -> Other

  let is_server path =
    let name = Filename.basename path in
    String.starts_with ~prefix:"ocamlmerlin-server" name
    || String.starts_with ~prefix:"ocamlmerlin_server" name

  let path_call ~call ~line path rest =
    match call with
    | "execve"
      when String.starts_with ~prefix:"execve(\"" line
           && is_server path
           && String.ends_with ~suffix:" = 0" line -> Exec_server
    | "getcwd" | "chdir" -> Cwd path
    | "open" | "openat" | "openat2" ->
      if is_write_only rest then Other else Read path
    | "stat"
    | "lstat"
    | "newfstatat"
    | "fstatat64"
    | "statx"
    | "access"
    | "faccessat"
    | "faccessat2"
    | "readlink"
    | "readlinkat"
    | "execve"
    | "execveat"
    | "statfs"
    | "getxattr"
    | "lgetxattr"
    | "listxattr"
    | "llistxattr"
    | "inotify_add_watch" -> Read path
    | _ -> Other

  let is_name_char = function
    | 'a' .. 'z' | '0' .. '9' | '_' -> true
    | _ -> false

  let parse line =
    if String.starts_with ~prefix:"+++ " line then Exit
    else
      match String.index_opt line '(' with
      | None -> Other
      | Some i -> (
        match String.sub line 0 i with
        | "clone" | "clone3" -> clone line
        | call when i > 0 && String.for_all is_name_char call -> (
          match path_and_rest line with
          | None -> Other
          | Some (path, rest) -> (
            match Marker.of_call path with
            | Some marker -> Marker marker
            | None -> path_call ~call ~line path rest))
        | _ -> Other)
end

module Task = struct
  type phase = Before_exec | Before_start | Checking

  type t =
    { phase : phase;
      depth : int;
      passed : bool;
      exited : bool;
      cwd : string;
      rev_threads : int list;
      rev_errors : string list
    }

  type line = { file : string; number : int; text : string }

  let fail t { file; number; text } message =
    let error =
      Printf.sprintf "%s:%d: %s\n  %s\n  cwd: %s" file number message text t.cwd
    in
    { t with rev_errors = error :: t.rev_errors }

  let step t ~scratch line =
    match Event.parse line.text with
    | Exit -> { t with exited = true }
    | Exec_server when t.phase = Before_exec -> { t with phase = Before_start }
    | _ when t.phase = Before_exec -> t
    | Marker Start -> { t with phase = Checking }
    | Marker Enter -> { t with depth = t.depth + 1 }
    | Marker Leave ->
      if t.depth = 0 then fail t line "Io operation ended twice"
      else { t with depth = t.depth - 1 }
    | Marker Passed -> { t with passed = true }
    | Marker Failed ->
      fail t line
        "Merlin_workspace.Self_check failed; see the stderr of the server"
    | Cwd cwd -> { t with cwd }
    | Thread tid -> { t with rev_threads = tid :: t.rev_threads }
    | Read path ->
      if
        t.phase = Checking && t.depth = 0 && path <> ""
        && not (String.starts_with ~prefix:scratch path)
      then fail t line "read outside Merlin_workspace.Io"
      else t
    | Exec_server | Other -> t

  let finish t ~main line =
    if not t.exited then
      fail t line "trace incomplete: the process was still running"
    else if t.phase = Before_start then
      fail t line "Merlin ran without MERLIN_WORKSPACE_CHECK"
    else if t.depth <> 0 then fail t line "Io operation never ended"
    else if main && not t.passed then
      fail t line "Merlin exited without Self_check reporting success"
    else t

  let check file ~scratch ~phase =
    let initial =
      { phase;
        depth = 0;
        passed = false;
        exited = false;
        cwd = "?";
        rev_threads = [];
        rev_errors = []
      }
    in
    let first = { file = Filename.basename file; number = 0; text = "" } in
    List.fold_left
      (fun (t, prev) text ->
        let line = { prev with number = prev.number + 1; text } in
        (step t ~scratch line, line))
      (initial, first) (read_lines file)

  (* A launch also traces subprocesses. Only an exec of the server
     identifies a main thread. Child threads are checked from birth. *)
  let main file ~scratch =
    let t, last = check file ~scratch ~phase:Before_exec in
    match t.phase with
    | Before_exec -> None
    | Before_start | Checking -> Some (finish t ~main:true last)

  let thread file ~scratch =
    let t, last = check file ~scratch ~phase:Checking in
    finish t ~main:false last
end

let rec check_server ~report ~scratch ~prefix (task : Task.t) =
  List.iter report (List.rev task.rev_errors);
  List.iter
    (fun tid ->
      let file = prefix ^ string_of_int tid in
      if Sys.file_exists file then
        check_server ~report ~scratch ~prefix (Task.thread file ~scratch)
      else report (Filename.basename file ^ ": no trace for this thread"))
    (List.rev task.rev_threads)

let check_launch ~report ~scratch ~traces ~files (pid, status) =
  if status = "strace-missing" then
    report
      "Merlin's tests need strace on Linux, to check how Merlin reads files, \
       but it isn't in PATH. Install it (e.g. apt-get install strace)."
  else
    let prefix = Filename.concat traces ("merlin." ^ pid ^ ".") in
    let servers =
      files
      |> List.filter (String.starts_with ~prefix)
      |> List.filter_map (Task.main ~scratch)
    in
    match servers with
    | [] ->
      report
        (Printf.sprintf
           "strace didn't trace Merlin server %s (%s). Merlin's tests need \
            strace on Linux, and it must be able to trace processes here with \
            --seccomp-bpf: check that ptrace is allowed (e.g. \
            kernel.yama.ptrace_scope, or the capabilities of a container)."
           pid status)
    | servers -> List.iter (check_server ~report ~scratch ~prefix) servers

(* The wrapper creates an empty launch record before starting strace and
   fills it in only once all the traces are complete. *)
let rec wait_for_status file =
  match read_lines file with
  | [] ->
    Unix.sleepf 0.01;
    wait_for_status file
  | lines -> String.trim (String.concat " " lines)

let check dir =
  let launches = Filename.concat dir "launches" in
  let traces = Filename.concat dir "traces" in
  let scratch = Filename.concat dir "tmp" ^ "/" in
  let statuses =
    Sys.readdir launches |> Array.to_list |> List.sort String.compare
    |> List.map (fun pid ->
        (pid, wait_for_status (Filename.concat launches pid)))
  in
  let files =
    Sys.readdir traces |> Array.to_list |> List.map (Filename.concat traces)
  in
  let seen = Hashtbl.create 16 in
  let report error =
    if not (Hashtbl.mem seen error) then (
      Hashtbl.add seen error ();
      prerr_endline error)
  in
  List.iter (check_launch ~report ~scratch ~traces ~files) statuses;
  if Hashtbl.length seen <> 0 then (
    Printf.eprintf "The workspace trace check failed (%d Merlin servers)\n"
      (List.length statuses);
    exit 1)

let () =
  match Sys.argv with
  | [| _; dir |] -> check dir
  | _ ->
    prerr_endline "Usage: check-workspace-reads DIR";
    exit 2
