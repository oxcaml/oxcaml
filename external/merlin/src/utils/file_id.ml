type t = Merlin_workspace.Stats.t option

type kind = File | Directory

let get_res ~kind filename =
  let stats =
    match kind with
    | File -> Merlin_workspace.Io.file_stats filename
    | Directory -> Merlin_workspace.Io.dir_stats filename
  in
  match stats with
  | Some stats -> Ok (Some stats)
  | None -> Error ("Stat for" ^ filename ^ "couldn't be gathered")

let is_covered ~kind filename =
  match kind with
  | File -> Merlin_workspace.Io.is_file_covered filename
  | Directory -> Merlin_workspace.Io.is_dir_covered filename

let get ~kind filename =
  match get_res ~kind filename with
  | Ok fn -> fn
  | Error _ -> None

let check a b = a == b || Option.equal Merlin_workspace.Stats.equal a b

let cache = ref None

let with_cache k = Std.let_ref cache (Some (Hashtbl.create 7)) k

let get ~kind filename =
  match !cache with
  | None -> get ~kind filename
  | Some table -> (
    match Hashtbl.find table (filename, kind) with
    | stats ->
      Logger.log ~section:"stat_cache" ~title:"reuse cache" "%s" filename;
      stats
    | exception Not_found ->
      let stats = get ~kind filename in
      Hashtbl.add table (filename, kind) stats;
      stats)
