(* TEST
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/nongen_module_native.ml. *)

(* The types of a compilation unit, including those in its submodules, must
   not contain non-generalizable type variables. *)
module M = struct
  let r = ref ([], [])
end
