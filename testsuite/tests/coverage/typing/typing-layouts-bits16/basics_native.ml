(* TEST
 flags = "-extension layouts_beta";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "0";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-layouts-bits16/basics.ml (expect test): an item
   of it that reaches code that no other test in stage 1 reaches, with the type
   it uses, compiled with ocamlopt.opt, as oxpect can't run it: linking it needs
   C functions that the test doesn't provide. *)

type t10 : bits16 addressable

external f10_13 : (t10 [@unsafe_unextended]) -> unit = "foo" "bar";;
;;
