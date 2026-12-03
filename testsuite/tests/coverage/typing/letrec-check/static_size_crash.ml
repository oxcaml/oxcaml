(* TEST
 flags = "-extension-universe alpha";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/letrec-check/static_size.ml, an expect test. *)

(* From static_size.ml (see there): the compiler fails, which oxpect can't record as it compiles the test as one file. *)

let rec x = let _ = fun () -> x in let module M = N in (module M : T)
