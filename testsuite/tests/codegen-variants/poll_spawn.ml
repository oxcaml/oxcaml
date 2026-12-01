(* TEST
 {
   codegen_variant = "+poll";
   variant_available;
   multicore;
   compiler_directory_suffix = ".poll";
   reference = "${test_source_directory}/poll_spawn.polled.reference";
   native;
 }{
   codegen_variant = "+poll";
   variant_available;
   compiler_directory_suffix = ".one";
   reference = "${test_source_directory}/poll_spawn.one.reference";
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   check-ocamlopt.byte-output;
   ocamlrunparam = "d=1";
   run;
   check-program-output;
 }{
   no-poll-insertion;
   compiler_directory_suffix = ".unpolled";
   reference = "${test_source_directory}/poll_spawn.unpolled.reference";
   native;
 }{
   no-poll-insertion;
   compiler_directory_suffix = ".override";
   reference = "${test_source_directory}/poll_spawn.override.reference";
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   check-ocamlopt.byte-output;
   ocamlrunparam = "d=2";
   run;
   check-program-output;
 }
*)

(* The Domain.spawn policy matrix of the unified (always
   multidomain-capable) runtime:
   - a program compiled and linked for a variant with poll insertion can
     spawn with default runtime parameters: the word
     caml_startup_poll_insertion of its startup object is 1, so
     max_domains defaults to Max_domains_def;
   - OCAMLRUNPARAM d=1 keeps that program to one domain, without a
     warning: the spawn fails as it does at any domain limit;
   - the same program compiled for a variant without poll insertion
     defaults to max_domains = 1 and the spawn fails with a hint naming
     the cause;
   - OCAMLRUNPARAM d=2 overrides the cap of that binary: the spawn
     succeeds, after a startup warning on stderr. *)

let () =
  match Domain.spawn (fun () -> 6 * 7) with
  | d -> Printf.printf "spawned: %d\n" (Domain.join d)
  | exception Failure msg -> Printf.printf "spawn failed: %s\n" msg
