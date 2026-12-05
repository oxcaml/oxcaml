(* TEST
 ocamlrunparam = "b=0";
 flags = "-extension-universe alpha";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-unique/overwriting.ml (expect test): an item of
   it that reaches code that no other test in stage 1 reaches, compiled with
   ocamlopt.opt, as oxpect can't run it: the compiler fails after type checking
   it (Location.todo_overwrite_not_implemented). *)

(********************************)
(* Overwriting (labeled) tuples *)
type tuple_unlabeled = string * string

let update (r : tuple_unlabeled @ unique) : tuple_unlabeled =
  let x = overwrite_ r with (_, _) in
  x
