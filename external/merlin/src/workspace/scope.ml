let compare_targets (type k) (a : k Target.t) (b : k Target.t) =
  match (a, b) with
  | File a, File b -> Path.compare a b
  | Files_in { dir; filter }, Files_in { dir = dir'; filter = filter' }
  | Listing { dir; filter }, Listing { dir = dir'; filter = filter' } -> (
    match Path.compare dir dir' with
    | 0 -> Target.Filter.compare filter filter'
    | n -> n)

let { Merlin_logger.log } = Merlin_logger.for_section "workspace"

module Make (B : Backend.S) = struct
  (* A registration with the backend, shared by the scopes that hold it. *)
  type 'kind shared =
    { token : 'kind B.token; target : 'kind Target.t; mutable holders : int }

  let log_batch ~title entries =
    let print_batch () entries =
      let pp_entry fmt entry = Target.pp fmt entry.target in
      Format.asprintf "@[<v>batch size: %d@,%a@]" (List.length entries)
        (Format.pp_print_list pp_entry)
        entries
    in
    try log ~title "%a" print_batch entries with Sys_error _ -> ()

  let register targets =
    let tokens = B.register targets in
    let entries =
      List.map2
        (fun target token -> { token; target; holders = 0 })
        targets tokens
    in
    log_batch ~title:"register" entries;
    entries

  let deregister = function
    | [] -> ()
    | entries ->
      B.deregister (List.map (fun entry -> entry.token) entries);
      log_batch ~title:"deregister" entries

  type 'kind table = ('kind Target.t, 'kind shared) Hashtbl.t

  (* The registrations that some scope holds, so that each target is registered once. *)
  module Shared = struct
    (* Protects the shared and per-scope tables. Hold it across [B.register]
       and [B.deregister] so that a new registration cannot overlap the old one. *)
    let mutex = Mutex.create ()
    let files : Target.file table = Hashtbl.create 16
    let files_in : Target.files_in table = Hashtbl.create 16
    let listings : Target.listing table = Hashtbl.create 16
  end

  type t =
    { id : int;
      name : string;
      files : Target.file table;
      files_in : Target.files_in table;
      files_in_by_dir : (Path.t, Target.files_in shared) Hashtbl.t;
          (* Index [files_in] by directory to find targets that cover a file. *)
      listings : Target.listing table;
      mutable is_released : bool
    }

  (* The scopes that were not released, to find the ones that never are. *)
  module Live = struct
    let mutex = Mutex.create ()
    let next_id = ref 0
    let by_id : (int, t) Hashtbl.t = Hashtbl.create 16

    let add scope_with_id =
      Mutex.protect mutex (fun () ->
          let id = !next_id in
          incr next_id;
          let scope = scope_with_id ~id in
          Hashtbl.add by_id id scope;
          scope)

    let remove t = Mutex.protect mutex (fun () -> Hashtbl.remove by_id t.id)

    let all () =
      Mutex.protect mutex (fun () ->
          Hashtbl.to_seq_values by_id
          |> List.of_seq
          |> List.sort (fun a b -> Int.compare a.id b.id))
  end

  let live = Live.all

  let create ~name =
    Live.add (fun ~id ->
        { id;
          name;
          files = Hashtbl.create 16;
          files_in = Hashtbl.create 16;
          files_in_by_dir = Hashtbl.create 16;
          listings = Hashtbl.create 16;
          is_released = false
        })

  let name t = t.name

  let num_registrations t =
    Mutex.protect Shared.mutex (fun () ->
        Hashtbl.length t.files + Hashtbl.length t.files_in
        + Hashtbl.length t.listings)

  let release t =
    if t.is_released then failwith ("Scope released twice: " ^ t.name);
    t.is_released <- true;
    Live.remove t;
    Hashtbl.clear t.files_in_by_dir;
    (* Deregisters the registrations that no other scope holds. *)
    let release_all table ~shared =
      Mutex.protect Shared.mutex (fun () ->
          let held = List.of_seq (Hashtbl.to_seq_values table) in
          Hashtbl.clear table;
          held
          |> List.filter_map (fun entry ->
              entry.holders <- entry.holders - 1;
              match entry.holders with
              | 0 ->
                Hashtbl.remove shared entry.target;
                Some entry
              | _ -> None)
          |> deregister)
    in
    (* Deregister each kind even if deregistering another one raises. *)
    Fun.protect
      (fun () -> release_all t.files ~shared:Shared.files)
      ~finally:(fun () ->
        Fun.protect
          (fun () -> release_all t.files_in ~shared:Shared.files_in)
          ~finally:(fun () -> release_all t.listings ~shared:Shared.listings))

  let tables (type k) t (target : k Target.t) : k table * k table =
    match target with
    | File _ -> (t.files, Shared.files)
    | Files_in _ -> (t.files_in, Shared.files_in)
    | Listing _ -> (t.listings, Shared.listings)

  let add (type k) t (targets : k Target.t list) =
    if t.is_released then failwith ("Registered in a released scope: " ^ t.name);
    match List.sort_uniq compare_targets targets with
    | [] -> ()
    | first :: _ as targets ->
      let table, shared = tables t first in
      let hold (entry : k shared) =
        if not (Hashtbl.mem table entry.target) then (
          entry.holders <- entry.holders + 1;
          Hashtbl.add table entry.target entry;
          match entry.target with
          | Files_in { dir; _ } -> Hashtbl.add t.files_in_by_dir dir entry
          | File _ | Listing _ -> ())
      in
      Mutex.protect Shared.mutex (fun () ->
          let unregistered =
            targets
            |> List.filter (fun target ->
                match Hashtbl.find_opt shared target with
                | Some entry ->
                  hold entry;
                  false
                | None -> true)
          in
          match unregistered with
          | [] -> ()
          | _ :: _ ->
            register unregistered
            |> List.iter (fun entry ->
                Hashtbl.add shared entry.target entry;
                hold entry))

  let find_files_in t path =
    let dir = Path.dirname path in
    let file_name = Path.basename path in
    Hashtbl.find_all t.files_in_by_dir dir
    |> List.find_opt (fun entry ->
        let (Target.Files_in { filter; _ }) = entry.target in
        Target.Filter.matches filter ~file_name)

  type file_source = File of B.Artifact.t | Files_in of B.Dir_artifacts.t

  let file_source t path =
    Mutex.protect Shared.mutex (fun () ->
        match Hashtbl.find_opt t.files (File path) with
        | Some { token = File file; _ } -> Some (File file)
        | None ->
          find_files_in t path
          |> Option.map (fun { token = Files_in dir; _ } -> Files_in dir))

  let covers_file t path = Option.is_some (file_source t path)

  let find_file t path =
    file_source t path
    |> Option.map (function
      | File file -> file
      | Files_in dir -> B.Dir_artifacts.find dir ~file_name:(Path.basename path))

  let find_listing t dir ~filter =
    Mutex.protect Shared.mutex (fun () ->
        match Hashtbl.find_opt t.listings (Listing { dir; filter }) with
        | Some { token = Listing listing; _ } -> Some listing
        | None -> None)

  let covers_listing t dir ~filter = Option.is_some (find_listing t dir ~filter)
end
