(* TEST
 readonly_files = "static_attr_with_mli.mli";
 setup-ocamlc.opt-build-env;
 module = "static_attr_with_mli.mli";
 ocamlc.opt;
 module = "static_attr_with_mli.ml";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* This unit has [[@@@static]] but its [.mli] is dynamic *)

[@@@static]

let x = 1

(* From testsuite/tests/layout_poly/static_attribute/static_attr_with_mli.ml,
   compiled with the native compiler rather than the bytecode one, so that the
   compiler records its coverage. Copies of
   static_attr_with_mli.compilers.reference, static_attr_with_mli.mli from
   there. *)
