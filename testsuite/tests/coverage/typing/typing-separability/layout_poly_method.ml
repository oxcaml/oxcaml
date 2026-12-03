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
   testsuite/tests/typing-separability/layout_poly_method.ml, an expect test. *)

(* Compiled with ocamlopt.opt rather than oxpect: the compiler fails, which oxpect can't record as it compiles the test as one file. *)

(* CR-someday: checking the separability of a layout-polymorphic method
   type in the argument of an abstract type fails an assertion. Its type
   variable is bound by the method type, so the check should succeed. *)
type 'a abs
type t = < m : (repr_ 'a). 'a -> 'a > abs
