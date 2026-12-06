(* TEST
 setup-ocamlc.opt-build-env;
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* This unit is compiled without [-extension layout_poly_alpha]. *)

[@@@static]

(* From
   testsuite/tests/layout_poly/static_attribute/static_attr_without_extension.
   ml, compiled with the native compiler rather than the bytecode one, so that
   the compiler records its coverage. Copies of
   static_attr_without_extension.compilers.reference from there. *)
