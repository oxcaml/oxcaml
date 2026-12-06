(* TEST
 setup-ocamlopt.opt-build-env;
 all_modules = "intf_mismatch_native.mli intf_mismatch_native.ml";
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/intf_mismatch_native.ml. *)

(* An implementation must match its interface. *)
let x = 1
