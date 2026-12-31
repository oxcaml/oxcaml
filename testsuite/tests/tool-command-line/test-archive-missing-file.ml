(* TEST
 setup-ocamlopt.opt-build-env;
 all_modules = "missing.cmx";
 flags = "-a";
 program = "lib.cmxa";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(*
  This test makes sure that ocamlopt reports a file that it cannot find
  when it builds a library, as it does when it links a program.
  The test does not need to contain any OCaml code.
*)
