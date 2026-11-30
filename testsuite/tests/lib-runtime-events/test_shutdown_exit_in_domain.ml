(* TEST
 multicore;
 set OCAML_RUNTIME_EVENTS_START = "1";
 ocamlrunparam += ",c=1";
 { bytecode; }
 { native; }
*)

(* As test_shutdown_unjoined_domain.ml, but a spawned domain calls [exit]
   while the initial domain is still running. *)

let () =
  let d = Domain.spawn (fun () -> print_endline "domain exiting"; exit 0) in
  Domain.join d;
  print_endline "unreachable"
