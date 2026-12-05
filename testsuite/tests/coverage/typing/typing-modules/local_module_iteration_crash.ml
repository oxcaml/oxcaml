(* TEST
 ocamlrunparam = "b=0";
 flags = "-extension-universe alpha";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/local_module_iteration.ml, an expect test. *)

(* From local_module_iteration.ml (see there): the compiler fails, which oxpect can't record as it compiles the test as one file. *)

type r = { a : int; b : int }
let h () =
  let module M = struct
    let s (r : r) = overwrite_ r with { a = 1; b = _ }
  end in
  M.s
