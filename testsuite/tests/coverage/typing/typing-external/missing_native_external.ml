(* TEST
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-external/missing_native_external.ml. *)

(* In native code, a C external with more than 5 arguments needs a second
   stub, which takes them separately. *)
(* CR-someday: the second line of the message is indented too much, because
   the format string of the error contains the indentation of its source. *)
external f : int -> int -> int -> int -> int -> int -> int = "f"
