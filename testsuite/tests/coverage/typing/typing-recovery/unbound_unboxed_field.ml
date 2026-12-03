(* TEST
   flags = " -typing-recovery";
   ocamlc_opt_exit_status = "2";
   setup-ocamlc.opt-build-env;
   compile_only = "true";
   ocamlc.opt;
   check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/unbound_unboxed_field.ml. *)

(* CR-someday: with typing recovery, the projection of an unbound unboxed
   record field makes the compiler fail, as the label made up for it is
   mutable. It should report the unbound field instead. *)

let f r = r.#unbound_field
