(* TEST
 flags = " -typing-recovery";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/extension_constructors_native.ml. *)

(* An unbound type constructor in an extension constructor or an exception is
   recovered from as a type variable, which is not reported as unbound. *)

type e = ..

type e += A of int * unknown

exception E of unknown

let x : string = 1
