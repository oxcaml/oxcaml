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
   testsuite/tests/layout_poly/repr_univar_kind_error.ml, an expect test. *)

(* Compiled with ocamlopt.opt rather than oxpect: the compiler fails, which oxpect can't record as it compiles the test as one file. *)

(* CR-someday: a layout-polymorphic variable inferred to have a more
   specific kind than declared makes the type checker fail while reporting
   the error, as the inferred layout is a layout variable. It should report
   the kind error. *)

type ('a : any mod portable) p
let f : (repr_ 'a). 'a p -> int = fun _ -> 1
