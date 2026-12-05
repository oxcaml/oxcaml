(* testsuite/tests/typing-modes/test_morph_compose.ml as a unit test: the
   testsuite runs it only with ocamlcommon, which the dune test rules of stage
   1 do not build, and its coverage is then not recorded. *)

let () =
  Mode.For_testing.check_composition_jobs ~full:false ()
  |> List.iter (fun job ->
    match job () with
    | Ok () -> ()
    | Error error ->
      failwith
        (Format_doc.asprintf "%a"
           Mode.For_testing.print_error
           error));
  print_endline
    "All partial-coverage morphism composition checks succeeded: composed \
     morphisms agree with applying each morphism in sequence."
