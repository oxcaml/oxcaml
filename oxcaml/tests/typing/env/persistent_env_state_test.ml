(* A persistent environment can be told whether it may load .cmi files, and the
   interfaces that an interface depends on are only known once it has been
   loaded. *)

let () =
  let penv : unit Persistent_env.t = Persistent_env.empty () in
  let show () =
    match Persistent_env.can_load_cmis penv with
    | Can_load_cmis -> "can"
    | Cannot_load_cmis _ -> "cannot"
  in
  Printf.printf "initially: %s load cmis\n" (show ());
  Persistent_env.set_can_load_cmis penv
    (Cannot_load_cmis (Lazy_backtrack.log ()));
  Printf.printf "after forbidding it: %s load cmis\n" (show ());
  Persistent_env.set_can_load_cmis penv Can_load_cmis;
  Printf.printf "after allowing it again: %s load cmis\n" (show ());
  let deps =
    Persistent_env.loaded_transitive_dependencies penv
      (Compilation_unit.Name.Set.singleton
         (Compilation_unit.Name.of_string "Not_loaded"))
  in
  Printf.printf "dependencies of an interface that isn't loaded: %d\n"
    (Compilation_unit.Name.Set.cardinal deps)
