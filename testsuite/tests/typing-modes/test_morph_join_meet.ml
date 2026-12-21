(* TEST
 include ocamlcommon;
 native;
*)

let check name jobs =
  match Misc.Stdlib.List.iter_until_error jobs ~f:(fun job -> job ()) with
  | Ok () ->
    Printf.printf
      "All partial-coverage morphism %s checks succeeded: the %s of two \
       morphisms agrees with the pointwise %s of their outputs.\n"
      name name name
  | Error error ->
    print_endline (Format_doc.asprintf "%a" Mode.For_testing.print_error error)

let () =
  check "join" (Mode.For_testing.check_join_jobs ~full:false ());
  check "meet" (Mode.For_testing.check_meet_jobs ~full:false ())
