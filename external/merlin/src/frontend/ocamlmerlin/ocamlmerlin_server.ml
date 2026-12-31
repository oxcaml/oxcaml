let merlin_timeout =
  try float_of_string (Sys.getenv "MERLIN_TIMEOUT") with _ -> 600.0

module Server = struct
  let process_request { Os_ipc.wd; environ; argv; context = _ } =
    match Array.to_list argv with
    | "stop-server" :: _ -> raise Exit
    | args -> New_merlin.run ~new_env:(Some environ) (Some wd) args

  let process_client ~server client =
    let context = client.Os_ipc.context in
    Os_ipc.context_setup context;
    let close_with return_code =
      flush_all ();
      Os_ipc.context_close context ~return_code;
      (* The first flush may have failed due to IO errors, so flush again now that we've
         reset our file descriptors.  This may cause us to send random output to the
         server's stdout and stderr, but it's better than sending random output to the
         next client to connect. *)
      flush_all ()
    in
    match process_request client with
    | code -> close_with code
    | exception Exit ->
      Os_ipc.server_close server;
      close_with (-1);
      raise Exit
    | exception exn ->
      Logger.log ~section:"server" ~title:"process failed" "%a" Logger.exn exn;
      close_with (-1)

  let get_merlinid () =
    Merlin_workspace.Io.Scope.with_persistent
      (Merlin_workspace.Io.Scope.Persistent.global ()) (fun () ->
        File_id.get ~kind:File Sys.executable_name)

  let server_accept merlinid server =
    let rec loop total =
      let merlinid' = get_merlinid () in
      if total > merlin_timeout || not (File_id.check merlinid merlinid') then
        None
      else
        let timeout = max 10.0 (min 60.0 (merlin_timeout -. total)) in
        match Os_ipc.server_accept server ~timeout with
        | Some _ as result -> result
        | None -> loop (total +. timeout)
    in
    match Os_ipc.server_accept server ~timeout:1.0 with
    | Some _ as result -> result
    | None -> loop 1.0

  let rec loop merlinid server =
    match server_accept merlinid server with
    | None ->
      (* Timeout *)
      Os_ipc.server_close server
    | Some client ->
      let continue =
        match process_client ~server client with
        | exception Exit -> false
        | () -> true
      in
      if continue then loop merlinid server

  let start socket_path socket_fd =
    match Os_ipc.server_setup socket_path socket_fd with
    | None -> Logger.log ~section:"server" ~title:"cannot setup listener" ""
    | Some server ->
      (* If the client closes its connection, don't let it kill us with a SIGPIPE. *)
      if Sys.unix then Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
      loop (get_merlinid ()) server
end

let setup_io () =
  Merlin_workspace.Self_check.enable_if_requested ();
  at_exit (fun () ->
      Mpipeline.release_all_states ();
      Merlin_workspace.Self_check.report ())

let main () =
  setup_io ();
  (* Setup env for extensions *)
  Unix.putenv "__MERLIN_MASTER_PID" (string_of_int (Unix.getpid ()));
  match List.tl (Array.to_list Sys.argv) with
  | "single" :: args -> exit (New_merlin.run ~new_env:None None args)
  | "old-protocol" :: args -> Old_merlin.run args
  | [ "server"; socket_path; socket_fd ] -> Server.start socket_path socket_fd
  | ("-help" | "--help" | "-h" | "server") :: _ ->
    Printf.eprintf
      "Usage: %s <frontend> <arguments...>\n\
       Select the merlin frontend to execute. Valid values are:\n\n\
       - 'old-protocol' executes the merlin frontend from previous version.\n\
      \  It is a top level reading and writing commands in a JSON form.\n\n\
       - 'single' is a simpler frontend that reads input from stdin,\n\
      \  processes a single query and outputs result on stdout.\n\n\
       - 'server' works like 'single', but uses a background process to\n\
      \  speedup processing.\n\
       If no frontend is specified, it defaults to 'old-protocol' for\n\
       compatibility with existing editors.\n"
      Sys.argv.(0)
  | args -> Old_merlin.run args

let () =
  Lib_config.Json.set_pretty_to_string Yojson.Basic.pretty_to_string;
  let `Log_file_path log_file, `Log_sections sections = Log_info.get () in
  Logger.with_log_file log_file ~sections main
