(* TEST
 ocamlrunparam = "b=0";
 readonly_files = "recmod_kind_a.ml recmod_kind_b.ml recmod_variant_a.ml recmod_variant_b.ml";
 setup-ocamlopt.opt-build-env;
 module = "recmod_kind_a.ml";
 ocamlopt.opt;
 module = "recmod_kind_b.ml";
 ocamlopt.opt;
 module = "recmod_variant_a.ml";
 ocamlopt.opt;
 module = "recmod_variant_b.ml";
 ocamlopt.opt;
 script = "rm -f recmod_kind_a.cmi recmod_variant_a.cmi";
 script;
 flags += " -I ocamlopt.opt";
 module = "recursive_modules_crash.ml";
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-abstract-kinds-missing-cmi/recursive_modules.ml, an expect test. *)

(* From recursive_modules.ml (see there): the compiler fails, which oxpect can't record as it compiles the test as one file. *)

module rec M : module type of Recmod_variant_b = M
