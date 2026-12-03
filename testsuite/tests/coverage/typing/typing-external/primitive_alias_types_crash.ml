(* TEST
 ocamlrunparam = "b=0";
 flags = "-i";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-external/primitive_alias_types.ml, an expect test. *)

(* From primitive_alias_types.ml (see there): printing its signature fails an assertion, which oxpect can't record as it compiles the test as one file. *)

module type S = sig
  external g : (< m : 'a > -> (float [@unboxed]) as 'a) = "g" "g_nat"
end
