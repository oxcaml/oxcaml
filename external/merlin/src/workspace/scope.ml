module Dir_and_filter = struct
  type t = Path.t * Target.Filter.t

  let compare (dir1, filter1) (dir2, filter2) =
    match Path.compare dir1 dir2 with
    | 0 -> Target.Filter.compare filter1 filter2
    | n -> n
  ;;
end

let { Merlin_logger.log } = Merlin_logger.for_section "workspace"

module Make (B : Backend.S) = struct
  (* A registration with the backend, shared by the scopes that hold it. *)
  type 'kind shared =
    { token : 'kind B.token
    ; target : 'kind Target.t
    ; mutable holders : int
    }

  let log_batch ~title entries =
    let print_batch () entries =
      let pp_entry fmt entry = Target.pp fmt entry.target in
      Format.asprintf "@[<v>batch size: %d@,%a@]" (List.length entries)
        (Format.pp_print_list pp_entry)
        entries
    in
    try log ~title "%a" print_batch entries with Sys_error _ -> ()
  ;;

  let register targets =
    let tokens = B.register targets in
    let entries =
      List.map2
        (fun target token -> { token; target; holders = 0 })
        targets tokens
    in
    log_batch ~title:"register" entries;
    entries
  ;;

  let deregister = function
    | [] -> ()
    | entries ->
      B.deregister (List.map (fun entry -> entry.token) entries);
      log_batch ~title:"deregister" entries
  ;;

  (* The registrations that some scope holds, so that each target is registered once. *)
  module Shared = struct
    (* Protects the shared and per-scope tables. Hold it across [B.register]
       and [B.deregister] so that a new registration cannot overlap the old one. *)
    let mutex = Mutex.create ()
    let files : (Path.t, Target.file shared) Hashtbl.t = Hashtbl.create 16

    let files_in : (Dir_and_filter.t, Target.files_in shared) Hashtbl.t =
      Hashtbl.create 16
    ;;

    let listings : (Dir_and_filter.t, Target.listing shared) Hashtbl.t =
      Hashtbl.create 16
    ;;
  end

  type t =
    { id : int
    ; name : string
    ; files : (Path.t, Target.file shared) Hashtbl.t
    ; files_in : (Dir_and_filter.t, Target.files_in shared) Hashtbl.t
    ; files_in_filters : (Path.t, Target.Filter.t) Hashtbl.t
        (* The filters of [files_in] by directory, to find those that match a file. *)
    ; listings : (Dir_and_filter.t, Target.listing shared) Hashtbl.t
    ; mutable is_released : bool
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
    ;;

    let remove t = Mutex.protect mutex (fun () -> Hashtbl.remove by_id t.id)

    let all () =
      Mutex.protect mutex (fun () ->
        Hashtbl.to_seq_values by_id
        |> List.of_seq
        |> List.sort (fun a b -> Int.compare a.id b.id))
    ;;
  end

  let live = Live.all

  let create ~name =
    Live.add (fun ~id ->
      { id
      ; name
      ; files = Hashtbl.create 16
      ; files_in = Hashtbl.create 16
      ; files_in_filters = Hashtbl.create 16
      ; listings = Hashtbl.create 16
      ; is_released = false
      })
  ;;

  let name t = t.name

  let num_registrations t =
    Mutex.protect Shared.mutex (fun () ->
      Hashtbl.length t.files + Hashtbl.length t.files_in + Hashtbl.length t.listings)
  ;;

  let release t =
    if t.is_released then failwith ("Scope released twice: " ^ t.name);
    t.is_released <- true;
    Live.remove t;
    Hashtbl.clear t.files_in_filters;
    (* Deregisters the registrations that no other scope holds. *)
    let release_all table ~shared =
      Mutex.protect Shared.mutex (fun () ->
        let held = List.of_seq (Hashtbl.to_seq table) in
        Hashtbl.clear table;
        held |> List.filter_map (fun (key, entry) ->
          entry.holders <- entry.holders - 1;
          match entry.holders with
          | 0 ->
            Hashtbl.remove shared key;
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
  ;;

  (* Adds the [keys] that [table] doesn't have yet: the ones another scope holds are
     shared, and the rest are registered in one batch. *)
  let add ?(on_add = ignore) t table keys ~compare ~shared ~target =
    if t.is_released
    then failwith ("Registered in a released scope: " ^ t.name);
    let hold key entry =
      if not (Hashtbl.mem table key)
      then (
        entry.holders <- entry.holders + 1;
        Hashtbl.add table key entry;
        on_add key)
    in
    let keys = List.sort_uniq compare keys in
    Mutex.protect Shared.mutex (fun () ->
      let unregistered_keys =
        keys |> List.filter (fun key ->
          match Hashtbl.find_opt shared key with
          | Some entry ->
            hold key entry;
            false
          | None -> true)
      in
      match unregistered_keys with
      | [] -> ()
      | _ :: _ ->
        let entries = register (List.map target unregistered_keys) in
        List.iter2
          (fun key entry ->
            Hashtbl.add shared key entry;
            hold key entry)
          unregistered_keys entries)
  ;;

  let add_files t paths =
    add t t.files paths ~compare:Path.compare ~shared:Shared.files
      ~target:(fun path -> Target.File path)
  ;;

  let add_files_in t dirs ~filter =
    add
      t
      t.files_in
      (List.map (fun dir -> dir, filter) dirs)
      ~compare:Dir_and_filter.compare
      ~shared:Shared.files_in
      ~target:(fun (dir, filter) -> Target.Files_in { dir; filter })
      ~on_add:(fun (dir, filter) -> Hashtbl.add t.files_in_filters dir filter)
  ;;

  let find_files_in t path =
    let dir = Path.dirname path in
    let file_name = Path.basename path in
    Hashtbl.find_all t.files_in_filters dir
    |> List.find_map (fun filter ->
      if Target.Filter.matches filter ~file_name
      then Hashtbl.find_opt t.files_in (dir, filter)
      else None)
  ;;

  let add_listings t dirs ~filter =
    add
      t
      t.listings
      (List.map (fun dir -> dir, filter) dirs)
      ~compare:Dir_and_filter.compare
      ~shared:Shared.listings
      ~target:(fun (dir, filter) -> Target.Listing { dir; filter })
  ;;

  type file_source =
    | File of B.Artifact.t
    | Files_in of B.Dir_artifacts.t

  let file_source t path =
    Mutex.protect Shared.mutex (fun () ->
      match Hashtbl.find_opt t.files path with
      | Some { token = File file; _ } -> Some (File file)
      | None ->
        find_files_in t path
        |> Option.map (fun { token = Files_in dir; _ } -> Files_in dir))
  ;;

  let covers_file t path = Option.is_some (file_source t path)

  let find_file t path =
    file_source t path
    |> Option.map (function
      | File file -> file
      | Files_in dir -> B.Dir_artifacts.find dir ~file_name:(Path.basename path))
  ;;

  let find_listing t dir ~filter =
    Mutex.protect Shared.mutex (fun () ->
      match Hashtbl.find_opt t.listings (dir, filter) with
      | Some { token = Listing listing; _ } -> Some listing
      | None -> None)
  ;;

  let covers_listing t dir ~filter = Option.is_some (find_listing t dir ~filter)
end
