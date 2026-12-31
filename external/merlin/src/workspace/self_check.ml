module Checked_backend (B : Backend.S) = struct
  type 'kind owner =
    { id : int
    ; target : 'kind Target.t
    ; inner : 'kind B.token
    }

  let mutex = Mutex.create ()
  let next_id = ref 0
  let live : (Target.Packed.t, int) Hashtbl.t = Hashtbl.create 16

  let check_live owner =
    if Hashtbl.find_opt live (T owner.target) <> Some owner.id
    then
      Format.kasprintf failwith "Registration has ended: %a"
        Target.pp owner.target
  ;;

  let check_read owner = Mutex.protect mutex (fun () -> check_live owner)

  module Artifact = struct
    type t =
      | Direct of Target.file owner
      | Borrowed of Target.files_in owner * B.Artifact.t

    let get = function
      | Direct ({ inner = File file; _ } as owner) ->
        check_read owner;
        file
      | Borrowed (owner, file) ->
        check_read owner;
        file
    ;;

    let stats t = B.Artifact.stats (get t)
    let local_path t = B.Artifact.local_path (get t)
  end

  module Listing = struct
    type t = Target.listing owner

    let get (t : t) =
      check_read t;
      let (Listing listing) = t.inner in
      listing
    ;;

    let names t = B.Listing.names (get t)
    let stats t = B.Listing.stats (get t)
    let realpath t = B.Listing.realpath (get t)
  end

  module Dir_artifacts = struct
    type t = Target.files_in owner

    let find (t : t) ~file_name =
      check_read t;
      let (Files_in dir) = t.inner in
      Artifact.Borrowed (t, B.Dir_artifacts.find dir ~file_name)
    ;;
  end

  type _ token =
    | File : Artifact.t -> Target.file token
    | Files_in : Dir_artifacts.t -> Target.files_in token
    | Listing : Listing.t -> Target.listing token

  let token (type kind) (owner : kind owner) : kind token =
    match owner.inner with
    | File _ -> File (Direct owner)
    | Files_in _ -> Files_in owner
    | Listing _ -> Listing owner
  ;;

  let owner (type kind) (token : kind token) : kind owner =
    match token with
    | File (Direct owner) -> owner
    | Files_in owner -> owner
    | Listing owner -> owner
    | File (Borrowed _) -> assert false (* [token] is private. *)
  ;;

  let target token = (owner token).target

  let register targets =
    Mutex.protect mutex (fun () ->
      let batch = Hashtbl.create (List.length targets) in
      List.iter
        (fun target ->
          let key = Target.Packed.T target in
          if Hashtbl.mem live key || Hashtbl.mem batch key
          then
            Format.kasprintf failwith "Duplicate registration: %a"
              Target.pp target;
          Hashtbl.add batch key ())
        targets;
      let inners = B.register targets in
      List.map2
        (fun target inner ->
          let id = !next_id in
          incr next_id;
          Hashtbl.add live (T target) id;
          token { id; target; inner })
        targets inners)
  ;;

  let deregister tokens =
    let owners = List.map owner tokens in
    Mutex.protect mutex (fun () ->
      (* Check the whole batch first, so that a bad batch deregisters nothing. *)
      List.iter check_live owners;
      let ids = List.map (fun owner -> owner.id) owners in
      if List.length (List.sort_uniq Int.compare ids) <> List.length ids
      then failwith "Repeated registration in one deregistration batch";
      B.deregister (List.map (fun owner -> owner.inner) owners);
      List.iter (fun owner -> Hashtbl.remove live (T owner.target)) owners)
  ;;

  let dune_workspace_root = B.dune_workspace_root

  let live_targets () =
    Mutex.protect mutex (fun () ->
      Hashtbl.to_seq live
      |> List.of_seq
      |> List.sort (fun (_, a) (_, b) -> Int.compare a b)
      |> List.map fst)
  ;;
end

module Marker = struct
  type t = Start | Enter | Leave | Passed | Failed

  let prefix = "/merlin-workspace-check/"

  let to_string = function
    | Start -> "start"
    | Enter -> "enter"
    | Leave -> "leave"
    | Passed -> "passed"
    | Failed -> "failed"
  ;;

  let to_call t = prefix ^ to_string t

  let of_call path =
    List.find_opt
      (fun marker -> String.equal path (to_call marker))
      [ Start; Enter; Leave; Passed; Failed ]
  ;;

  (* Use [access] on a nonexistent path so a tracer sees the marker in order
     with the process's other filesystem calls. *)
  let emit t =
    match Unix.access (to_call t) [ F_OK ] with
    | () | (exception Unix.Unix_error _) -> ()
  ;;
end

module Marked_io (Io : Io.S) = struct
  include Io

  let marked f =
    Marker.emit Enter;
    Fun.protect ~finally:(fun () -> Marker.emit Leave) f
  ;;

  let file_stats path = marked (fun () -> Io.file_stats path)
  let file_exists path = marked (fun () -> Io.file_exists path)
  let open_in_bin path = marked (fun () -> Io.open_in_bin path)
  let read_file path = marked (fun () -> Io.read_file path)
  let digest path = marked (fun () -> Io.digest path)
  let local_path path = marked (fun () -> Io.local_path path)
  let dir_entries ?all_files dir = marked (fun () -> Io.dir_entries ?all_files dir)
  let dir_stats dir = marked (fun () -> Io.dir_stats dir)
  let dir_realpath dir = marked (fun () -> Io.dir_realpath dir)

  let dune_workspace_root ~containing =
    marked (fun () -> Io.dune_workspace_root ~containing)
  ;;
end

let is_enabled = ref false
let has_reported = ref false

let enable_if_requested () =
  match Sys.getenv_opt "MERLIN_WORKSPACE_CHECK" with
  | None | Some "" -> ()
  | Some (_ : string) ->
    if not !is_enabled
    then (
      is_enabled := true;
      Io.set_implementation
        (module Marked_io (Io.Make (Checked_backend (Local_disk))) : Io.S);
      Marker.emit Start)
;;

type error =
  { num_stray_reads : int;
    first_stray_reads : string list;
    leaked_scopes : (name:string * num_registrations:int) list
  }

let check (module Io : Io.S) =
  Io.Scope.Stray.release_stray ();
  Io.Scope.Persistent.release (Io.Scope.Persistent.global ());
  let num_stray_reads = Io.Scope.Stray.num_stray_reads () in
  let leaked_scopes = Io.Scope.leaked_scopes () in
  if num_stray_reads = 0 && leaked_scopes = []
  then Ok ()
  else
    let first_stray_reads = Io.Scope.Stray.first_stray_reads () in
    Error { num_stray_reads; first_stray_reads; leaked_scopes }
;;

let report () =
  if !is_enabled && not !has_reported
  then (
    has_reported := true;
    match check (module Io) with
    | Ok () -> Marker.emit Passed
    | Error { num_stray_reads; first_stray_reads; leaked_scopes } ->
      Marker.emit Failed;
      Format.eprintf "Merlin_workspace self check failed: %d stray reads@."
        num_stray_reads;
      List.iter (Format.eprintf "  stray read: %s@.") first_stray_reads;
      List.iter
        (fun (~name, ~num_registrations) ->
          Format.eprintf "  leaked scope: %s (%d registrations)@."
            name num_registrations)
        leaked_scopes
    | exception exn ->
      Marker.emit Failed;
      Format.eprintf "Merlin_workspace self check raised: %s@."
        (Printexc.to_string exn))
;;
