(* TEST
 flags = "-extension-universe alpha";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-warnings/counter_example_printing.ml, an expect test. *)

(* From counter_example_printing.ml (see there): the error has no location in an item, so oxpect can't record it. *)

let f = function (#1.0s, true) -> 1


(* Lists: a cons in the head of a cons is parenthesized, one in the tail is
   not; other constructors with two arguments are not parenthesized. *)
