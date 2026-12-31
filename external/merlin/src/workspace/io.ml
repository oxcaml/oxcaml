include Io_intf

let merlin_files = Target.Filter.merlin_files
let cmi_files : Target.Filter.t = Matching { extensions = [ "cmi" ]; names = [] }
let cmis_in dir = Target.Files_in { dir; filter = cmi_files }

module Make (B : Backend.S) = struct
  let is_used = ref false
  let has_been_used () = !is_used

  module Base_scope = struct
    include Scope.Make (B)

    let create ~name =
      is_used := true;
      create ~name
    ;;
  end

  (* A scope that is created when first needed, by [on_create], and can be used from any
     thread. Releasing it waits until no one holds it. If [release_is_final], later uses
     still work, but their registrations are released as soon as no one holds it. *)
  module Held_scope = struct
    type t =
      { name : string
      ; on_create : Base_scope.t -> unit
      ; release_is_final : bool
      ; mutex : Mutex.t
      ; mutable scope : Base_scope.t option
      ; mutable num_holders : int
      ; mutable release_pending : bool
      ; mutable released : bool
      }

    let create ~name ~on_create ~release_is_final =
      { name
      ; on_create
      ; release_is_final
      ; mutex = Mutex.create ()
      ; scope = None
      ; num_holders = 0
      ; release_pending = false
      ; released = false
      }
    ;;

    (* Called with the lock held. *)
    let release_now t =
      Option.iter Base_scope.release t.scope;
      t.scope <- None;
      t.release_pending <- false
    ;;

    let release t =
      Mutex.protect t.mutex (fun () ->
        if t.release_is_final then t.released <- true;
        match t.num_holders > 0 with
        | true -> t.release_pending <- true
        | false -> release_now t)
    ;;

    (* Call within [hold]. Only typer scopes register anything in [on_create]; they aren't
       shared between threads. *)
    let get_or_create_scope t =
      Mutex.protect t.mutex (fun () ->
        match t.scope with
        | Some scope -> scope
        | None ->
          let scope = Base_scope.create ~name:t.name in
          (match t.on_create scope with
           | () ->
             t.scope <- Some scope;
             scope
           | exception exn ->
             Base_scope.release scope;
             raise exn))
    ;;

    let current_scope t = Mutex.protect t.mutex (fun () -> t.scope)
    let find t ~f = Option.bind (current_scope t) f

    let num_registrations t =
      match current_scope t with
      | None -> 0
      | Some scope -> Base_scope.num_registrations scope
    ;;

    (* Runs [f], during which releasing [t] waits. *)
    let hold t ~f =
      Mutex.protect t.mutex (fun () -> t.num_holders <- t.num_holders + 1);
      Fun.protect f ~finally:(fun () ->
        Mutex.protect t.mutex (fun () ->
          t.num_holders <- t.num_holders - 1;
          if t.num_holders = 0 && (t.release_pending || t.released) then release_now t))
    ;;

    (* Runs [f] on the scope, created if needed, holding [t]. *)
    let use t ~f = hold t ~f:(fun () -> f (get_or_create_scope t))
  end

  module Persistent_scope = struct
    type t = Held_scope.t

    let create ~name =
      is_used := true;
      Held_scope.create ~name ~on_create:ignore ~release_is_final:true
    ;;

    let release = Held_scope.release

    (* Making it doesn't count as using the implementation: a read through it does. *)
    let global_scope =
      Held_scope.create ~name:"global persistent" ~on_create:ignore ~release_is_final:true
    ;;

    let global () = global_scope
  end

  module Ambient = struct
    (* Only mutated by the thread it belongs to. *)
    type t =
      { mutable state : Base_scope.t option
      ; mutable persistent : Persistent_scope.t option
      }

    let mutex = Mutex.create ()
    let by_thread : (int, t) Hashtbl.t = Hashtbl.create 16
    let thread_id () = Thread.id (Thread.self ())
    let empty () = { state = None; persistent = None }

    let find_or_create () =
      Mutex.protect mutex (fun () ->
        let id = thread_id () in
        match Hashtbl.find_opt by_thread id with
        | Some t -> t
        | None ->
          let t = empty () in
          Hashtbl.add by_thread id t;
          t)
    ;;

    let remove_if_empty t =
      if Option.is_none t.state && Option.is_none t.persistent
      then Mutex.protect mutex (fun () -> Hashtbl.remove by_thread (thread_id ()))
    ;;

    let find_map t ~f =
      match Option.bind t.persistent (Held_scope.find ~f) with
      | Some _ as found -> found
      | None -> Option.bind t.state f
    ;;

    (* Snapshot the bindings for one read. *)
    let current () =
      let find () = Hashtbl.find_opt by_thread (thread_id ()) in
      match Mutex.protect mutex find with
      | Some { state; persistent } -> { state; persistent }
      | None -> empty ()
    ;;
  end

  let with_state scope f =
    let ambient = Ambient.find_or_create () in
    let previous = ambient.state in
    ambient.state <- Some scope;
    Fun.protect f ~finally:(fun () ->
      ambient.state <- previous;
      Ambient.remove_if_empty ambient)
  ;;

  let with_persistent scope f =
    Held_scope.hold scope ~f:(fun () ->
      let ambient = Ambient.find_or_create () in
      let previous = ambient.persistent in
      ambient.persistent <- Some scope;
      Fun.protect f ~finally:(fun () ->
        ambient.persistent <- previous;
        Ambient.remove_if_empty ambient))
  ;;

  let with_query ~name f =
    match (Ambient.current ()).persistent with
    | Some _ -> f ()
    | None ->
      let scope = Persistent_scope.create ~name in
      Fun.protect
        (fun () -> with_persistent scope f)
        ~finally:(fun () -> Persistent_scope.release scope)
  ;;

  module Typer_scope = struct
    type t = Held_scope.t

    let create ~name ~visible_dirs ~hidden_dirs =
      is_used := true;
      let visible_dirs = List.map Path.of_string visible_dirs in
      let hidden_dirs = List.map Path.of_string hidden_dirs in
      Held_scope.create ~name ~release_is_final:true ~on_create:(fun scope ->
        Base_scope.add scope
          (List.map
             (fun dir -> Target.Listing { dir; filter = merlin_files })
             (visible_dirs @ hidden_dirs));
        Base_scope.add scope (List.map cmis_in visible_dirs))
    ;;

    let with_bound t f = Held_scope.use t ~f:(fun scope -> with_state scope f)
    let release = Held_scope.release
    let num_registrations = Held_scope.num_registrations
  end

  module Stray = struct
    (* Stray reads can come from any thread, so their counters are locked too. *)
    let mutex = Mutex.create ()

    let scope =
      Held_scope.create ~name:"stray reads" ~on_create:ignore ~release_is_final:false
    ;;

    let num_reads = ref 0
    let first_reads = Queue.create ()
    let max_first_reads = 50

    let read f ~what =
      Mutex.protect mutex (fun () ->
        incr num_reads;
        if Queue.length first_reads < max_first_reads
        then Queue.add what first_reads);
      Held_scope.use scope ~f
    ;;

    let release () = Held_scope.release scope
  end

  let num_stray_reads () = Mutex.protect Stray.mutex (fun () -> !Stray.num_reads)

  let first_stray_reads () =
    Mutex.protect Stray.mutex (fun () ->
      List.of_seq (Queue.to_seq Stray.first_reads))
  ;;

  let release_stray = Stray.release

  let describe scope =
    ~name:(Base_scope.name scope), ~num_registrations:(Base_scope.num_registrations scope)
  ;;

  let live_scopes () = List.map describe (Base_scope.live ())

  let leaked_scopes () =
    let ambient =
      Mutex.protect Ambient.mutex (fun () ->
        List.of_seq (Hashtbl.to_seq_values Ambient.by_thread))
    in
    let held = List.filter_map (fun t -> t.Ambient.persistent) ambient in
    let in_use =
      List.filter_map (fun t -> t.Ambient.state) ambient
      @ List.filter_map
          Held_scope.current_scope
          (Stray.scope :: Persistent_scope.global () :: held)
    in
    Base_scope.live ()
    |> List.filter (fun scope -> not (List.memq scope in_use))
    |> List.map describe
  ;;

  (* Each scope is held to keep its registrations alive. Registration may block, so don't
     hold the scope's mutex while registering a read. *)
  let find_or_register ambient ~what ~find ~prefer_typer ~register =
    match Ambient.find_map ambient ~f:find with
    | Some found -> found
    | None ->
      let register_and_find scope =
        register scope;
        match find scope with
        | Some found -> found
        | None ->
          failwith
            ("Registration doesn't cover the read it was made for: "
             ^ Base_scope.name scope)
      in
      (match ambient.state, ambient.persistent with
       | Some state, _ when prefer_typer -> register_and_find state
       | _, Some scope -> register_and_find (Held_scope.get_or_create_scope scope)
       | _, None -> Stray.read register_and_find ~what)
  ;;

  let artifact path =
    let path = Path.of_string path in
    let ambient = Ambient.current () in
    let find_or_register =
      find_or_register ambient ~what:(Path.to_string path) ~find:(fun scope ->
        Base_scope.find_file scope path)
    in
    match Path.Part.extension (Path.basename path) with
    | Some "cmi" when Option.is_some ambient.state ->
      find_or_register ~prefer_typer:true ~register:(fun scope ->
        Base_scope.add scope [ cmis_in (Path.dirname path) ])
    | Some _ | None ->
      find_or_register ~prefer_typer:false ~register:(fun scope ->
        Base_scope.add scope [ File path ])
  ;;

  let file_stats path = B.Artifact.stats (artifact path)

  let local_path path =
    B.Artifact.local_path (artifact path) |> Option.map Path.to_string
  ;;

  let is_covered path ~covers =
    let path = Path.of_string path in
    Option.is_some
      (Ambient.find_map (Ambient.current ()) ~f:(fun scope ->
         if covers scope path then Some () else None))
  ;;

  let is_file_covered path = is_covered path ~covers:Base_scope.covers_file

  let is_dir_covered path =
    is_covered path ~covers:(Base_scope.covers_listing ~filter:merlin_files)
  ;;

  let file_exists path = Option.is_some (file_stats path)
  let no_such_file path = Sys_error (path ^ ": No such file or directory")

  (* Errors about a file that is not available mention the path Merlin asked for, not the
     local one. *)
  let with_local_path path ~f =
    let artifact = artifact path in
    match B.Artifact.local_path artifact with
    | None -> raise (no_such_file path)
    | Some local_path ->
      (match f (Path.to_string local_path) with
       | result -> result
       | exception Sys_error (_ : string) when Option.is_none (B.Artifact.stats artifact)
         -> raise (no_such_file path))
  ;;

  let open_in_bin path = with_local_path path ~f:In_channel.open_bin

  let read_file path =
    with_local_path path ~f:(fun local_path ->
      In_channel.with_open_bin local_path In_channel.input_all)
  ;;

  let digest path =
    with_local_path path ~f:(fun local_path ->
      In_channel.with_open_bin local_path (fun ic -> Digest.channel ic (-1)))
  ;;

  let listing dir ~filter =
    let dir = Path.of_string dir in
    let ambient = Ambient.current () in
    find_or_register
      ambient
      ~what:("listing of " ^ Path.to_string dir)
      ~find:(fun scope -> Base_scope.find_listing scope dir ~filter)
      ~register:(fun scope -> Base_scope.add scope [ Listing { dir; filter } ])
      ~prefer_typer:false
  ;;

  let sorted_names listing =
    B.Listing.names listing
    |> List.map Path.Part.to_string
    |> List.sort_uniq String.compare
  ;;

  let dir_entries ?(all_files = false) dir =
    sorted_names (listing dir ~filter:(if all_files then All else merlin_files))
  ;;

  let dir_stats dir = B.Listing.stats (listing dir ~filter:merlin_files)

  let dir_realpath dir =
    Option.map
      Path.to_string
      (B.Listing.realpath (listing dir ~filter:merlin_files))
  ;;

  let dune_workspace_root ~containing =
    B.dune_workspace_root ~containing:(Path.of_string containing)
  ;;

  module Scope = struct
    module Typer = Typer_scope
    module Persistent = Persistent_scope

    let with_query = with_query
    let with_typer = Typer_scope.with_bound
    let with_persistent = with_persistent

    module Stray = struct
      let num_stray_reads = num_stray_reads
      let first_stray_reads = first_stray_reads
      let release_stray = release_stray
    end

    let live_scopes = live_scopes
    let leaked_scopes = leaked_scopes
  end
end

module Dispatch (Default : S) () = struct
  let current : (module S) ref = ref (module Default : S)

  let set_implementation io =
    let (module Current : S) = !current in
    if Current.has_been_used ()
    then failwith "Io.set_implementation: the current implementation was used";
    current := io
  ;;

  (* Everything below calls the current implementation. *)

  module Scope = struct
    module Typer = struct
      type t = T : (module S with type Scope.Typer.t = 'a) * 'a -> t

      let create ~name ~visible_dirs ~hidden_dirs =
        let (module Io : S) = !current in
        T ((module Io), Io.Scope.Typer.create ~name ~visible_dirs ~hidden_dirs)
      ;;

      let release (T ((module Io), t)) = Io.Scope.Typer.release t
      let num_registrations (T ((module Io), t)) = Io.Scope.Typer.num_registrations t
    end

    module Persistent = struct
      type t = T : (module S with type Scope.Persistent.t = 'a) * 'a -> t

      let create ~name =
        let (module Io : S) = !current in
        T ((module Io), Io.Scope.Persistent.create ~name)
      ;;

      let global () =
        let (module Io : S) = !current in
        T ((module Io), Io.Scope.Persistent.global ())
      ;;

      let release (T ((module Io), t)) = Io.Scope.Persistent.release t
    end

    let with_query ~name f =
      let (module Io : S) = !current in
      Io.Scope.with_query ~name f
    ;;

    let with_typer (Typer.T ((module Io), t)) f = Io.Scope.with_typer t f
    let with_persistent (Persistent.T ((module Io), t)) f = Io.Scope.with_persistent t f

    module Stray = struct
      let num_stray_reads () =
        let (module Io : S) = !current in
        Io.Scope.Stray.num_stray_reads ()
      ;;

      let first_stray_reads () =
        let (module Io : S) = !current in
        Io.Scope.Stray.first_stray_reads ()
      ;;

      let release_stray () =
        let (module Io : S) = !current in
        Io.Scope.Stray.release_stray ()
      ;;
    end

    let live_scopes () =
      let (module Io : S) = !current in
      Io.Scope.live_scopes ()
    ;;

    let leaked_scopes () =
      let (module Io : S) = !current in
      Io.Scope.leaked_scopes ()
    ;;
  end

  let file_stats path =
    let (module Io : S) = !current in
    Io.file_stats path
  ;;

  let file_exists path =
    let (module Io : S) = !current in
    Io.file_exists path
  ;;

  let open_in_bin path =
    let (module Io : S) = !current in
    Io.open_in_bin path
  ;;

  let read_file path =
    let (module Io : S) = !current in
    Io.read_file path
  ;;

  let digest path =
    let (module Io : S) = !current in
    Io.digest path
  ;;

  let local_path path =
    let (module Io : S) = !current in
    Io.local_path path
  ;;

  let is_file_covered path =
    let (module Io : S) = !current in
    Io.is_file_covered path
  ;;

  let dir_stats dir =
    let (module Io : S) = !current in
    Io.dir_stats dir
  ;;

  let dir_entries ?all_files dir =
    let (module Io : S) = !current in
    Io.dir_entries ?all_files dir
  ;;

  let dir_realpath dir =
    let (module Io : S) = !current in
    Io.dir_realpath dir
  ;;

  let is_dir_covered dir =
    let (module Io : S) = !current in
    Io.is_dir_covered dir
  ;;

  let dune_workspace_root ~containing =
    let (module Io : S) = !current in
    Io.dune_workspace_root ~containing
  ;;

  let has_been_used () =
    let (module Io : S) = !current in
    Io.has_been_used ()
  ;;
end

include Dispatch (Make (Local_disk)) ()
