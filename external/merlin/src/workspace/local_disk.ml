let stat path =
  match Unix.LargeFile.stat (Path.to_string path) with
  | stats -> Some stats
  | exception Unix.Unix_error _ -> None

let is_directory (stats : Unix.LargeFile.stats) =
  match stats.st_kind with
  | S_DIR -> true
  | S_REG | S_CHR | S_BLK | S_LNK | S_FIFO | S_SOCK -> false

module Artifact = struct
  type t = Path.t

  let file_stats t =
    match stat t with
    | Some stats when not (is_directory stats) -> Some stats
    | Some (_ : Unix.LargeFile.stats) | None -> None

  let stats t = Option.map Stats.of_unix (file_stats t)

  let local_path t =
    match file_stats t with
    | None -> None
    | Some (_ : Unix.LargeFile.stats) -> Some t
end

module Dir_artifacts = struct
  type t = { dir : Path.t }

  let find t ~file_name = Path.concat t.dir ~file_name
end

module Listing = struct
  type t = { dir : Path.t; filter : Target.Filter.t }

  let directory_stats t =
    match stat t.dir with
    | Some stats when is_directory stats -> Some stats
    | Some (_ : Unix.LargeFile.stats) | None -> None

  let names t =
    match Sys.readdir (Path.to_string t.dir) with
    | entries ->
      Array.to_list entries
      |> List.filter_map (fun name ->
          let name = Path.Part.of_string name in
          if Target.Filter.matches t.filter ~file_name:name then Some name
          else None)
    | exception Sys_error _ -> []

  let stats t = Option.map Stats.of_unix (directory_stats t)

  let realpath t =
    match directory_stats t with
    | None -> None
    | Some (_ : Unix.LargeFile.stats) -> (
      match Unix.realpath (Path.to_string t.dir) with
      | realpath -> Some (Path.of_string realpath)
      | exception Unix.Unix_error _ -> None)
end

type _ token =
  | File : Artifact.t -> Target.file token
  | Files_in : Dir_artifacts.t -> Target.files_in token
  | Listing : Listing.t -> Target.listing token

let register_one (type kind) (target : kind Target.t) : kind token =
  match target with
  | File path -> File path
  | Files_in { dir; filter = _ } -> Files_in { dir }
  | Listing { dir; filter } -> Listing { dir; filter }

let register targets = List.map register_one targets
let deregister (_ : _ token list) = ()

let dune_workspace_root ~containing =
  (* Dune prefers the outermost dune-workspace, or the outermost dune-project
     if no workspace file was found. *)
  let rec search dir ~workspace ~project =
    let contains file_name =
      Sys.file_exists (Filename.concat (Path.to_string dir) file_name)
    in
    let workspace = if contains "dune-workspace" then Some dir else workspace in
    let project = if contains "dune-project" then Some dir else project in
    let parent = Path.dirname dir in
    if Path.equal parent dir then
      match (~workspace, ~project) with
      | ~workspace:(Some root), ~project:(Some _ | None) -> Ok root
      | ~workspace:None, ~project:(Some root) -> Ok root
      | ~workspace:None, ~project:None ->
        Error (Failure ("No Dune workspace for " ^ Path.to_string containing))
    else search parent ~workspace ~project
  in
  search containing ~workspace:None ~project:None
