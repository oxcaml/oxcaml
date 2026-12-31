open Merlin_workspace

let ( ^/ ) = Filename.concat

let write_file ~path data =
  Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc data)

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then (
    mkdir_p (Filename.dirname dir);
    Unix.mkdir dir 0o700)

let rec remove path =
  match (Unix.lstat path).st_kind with
  | S_DIR ->
    Array.iter (fun file -> remove (path ^/ file)) (Sys.readdir path);
    Unix.rmdir path
  | _ -> Unix.unlink path

let with_files files f =
  let root = Filename.temp_dir "merlin-workspace" "" in
  Fun.protect
    ~finally:(fun () -> remove root)
    (fun () ->
      (* The temporary directory may itself be under a symlink. *)
      let root = Unix.realpath root in
      List.iter
        (fun file ->
          let path = root ^/ file in
          mkdir_p (Filename.dirname path);
          write_file ~path file)
        files;
      f ~root)

let print_scopes scopes =
  List.iter
    (fun (~name, ~num_registrations) ->
      Printf.printf "%S: %d registrations\n" name num_registrations)
    scopes

let relative_path ~root path =
  let prefix = root ^ "/" in
  if String.equal path root then "."
  else if String.starts_with ~prefix path then
    let n = String.length prefix in
    String.sub path n (String.length path - n)
  else failwith (Printf.sprintf "%S is outside %S" path root)

let with_logging_io files f =
  with_files files (fun ~root ->
      (* Print paths relative to [root]. *)
      let describe target =
        Format.asprintf "%a" Target.pp target
        |> Base.String.substr_replace_all ~pattern:(root ^ "/") ~with_:""
      in
      let log action targets =
        (* Normalize the order of the targets by sorting them. *)
        let targets = List.map describe targets |> List.sort String.compare in
        match targets with
        | [ target ] -> Format.printf "%s: %s@." action target
        | targets ->
          Format.printf "@[<v 2>%s:@,%a@]@." action
            Format.(pp_print_list pp_print_string)
            targets
      in
      let module Disk = Self_check.Checked_backend (Local_disk) in
      let module Logged = struct
        include Disk

        let register targets =
          log "register" targets;
          Disk.register targets

        let deregister tokens =
          log "deregister" (List.map Disk.target tokens);
          Disk.deregister tokens
      end in
      f ~root (module Io.Make (Logged) : Io.S);
      match Disk.live_targets () with
      | [] -> ()
      | targets ->
        let names = List.map (fun (Target.Packed.T t) -> describe t) targets in
        failwith ("Still registered: " ^ String.concat ", " names))
