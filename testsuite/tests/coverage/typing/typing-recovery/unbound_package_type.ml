(* TEST
 ocamlrunparam = "b=0";
   flags = " -typing-recovery";
   ocamlc_opt_exit_status = "2";
   setup-ocamlc.opt-build-env;
   compile_only = "true";
   ocamlc.opt;
   check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/unbound_package_type.ml. *)

(* A package constraint naming an unbound module type should be reported
   as such, as it is without typing recovery. *)

(* CR-someday: with typing recovery, the type checker replaces the package
   type by a type variable and then fails with a fatal error, as it expects
   a package type. *)
let _ = (module struct end : Unbound)
