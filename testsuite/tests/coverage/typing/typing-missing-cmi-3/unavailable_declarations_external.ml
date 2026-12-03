(* TEST
 readonly_files = "unavailable.ml uses_unavailable.ml";
 setup-ocamlopt.opt-build-env;
 module = "unavailable.ml";
 ocamlopt.opt;
 flags = "-no-alias-deps";
 module = "uses_unavailable.ml";
 ocamlopt.opt;
 script = "rm -f unavailable.cmi";
 script;
 flags = "";
 flags += " -I ocamlopt.opt";
 flags += " -i";
 module = "unavailable_declarations_external.ml";
 compile_only = "true";
 ocamlopt_opt_exit_status = "0";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-missing-cmi-3/unavailable_declarations.ml, an expect test. *)

(* From unavailable_declarations.ml (see there): the test refers to another compilation unit, which oxpect can't link. *)

external f : Uses_unavailable.s -> unit = "f"


(* The module alias [M] can't be expanded. *)
