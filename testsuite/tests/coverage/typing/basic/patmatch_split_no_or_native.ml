(* TEST
 flags = "-nostdlib -nopervasives";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "0";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/basic/patmatch_split_no_or.ml (expect test): an item of
   it that reaches code that no other test in stage 1 reaches, compiled with
   ocamlopt.opt, as oxpect can't run it: its -nopervasives leaves out the Stdlib
   that oxpect needs. *)

(******************************************************************************)

(* Check that the extra split indeed happens when the last row is made of
   "variables" only *)
let last_is_anys = function
  | true, false -> 1
  | _, false -> 2
  | _, _ -> 3
;;
