(* TEST
 ocamlrunparam = "b=0";
 flags = "-extension layout_poly_alpha";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/layout_poly/external_repr.ml, an expect test. *)

(* From external_repr.ml (see there): the compiler fails, which oxpect can't record as it compiles the test as one file. *)

external x : (repr_ 'a). 'a = "%opaque" [@@unsafe_unextended]
