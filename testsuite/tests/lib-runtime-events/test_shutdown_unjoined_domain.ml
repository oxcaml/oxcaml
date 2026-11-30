(* TEST
 multicore;
 set OCAML_RUNTIME_EVENTS_START = "1";
 ocamlrunparam += ",c=1";
 { bytecode; }
 { native; }
*)

(* With [c=1], [caml_shutdown] stops any domain that is still running when
   the program exits. It must tear the runtime events ring down before that. *)

let () =
  ignore (Domain.spawn (fun () -> while true do Domain.cpu_relax () done));
  print_endline "main exiting"
