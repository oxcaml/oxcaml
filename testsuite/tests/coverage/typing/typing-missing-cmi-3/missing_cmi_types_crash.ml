(* TEST
 ocamlrunparam = "b=0";
 readonly_files = "missing_original.ml missing_middle.ml";
 setup-ocamlc.opt-build-env;
 module = "missing_original.ml";
 ocamlc.opt;
 module = "missing_middle.ml";
 ocamlc.opt;
 script = "rm -f missing_original.cmi";
 script;
 flags += " -I ocamlc.opt";
 module = "missing_cmi_types_crash.ml";
 compile_only = "true";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-missing-cmi-3/missing_cmi_types.ml, an expect test. *)

(* From missing_cmi_types.ml (see there): the compiler fails, which oxpect can't record as it compiles the test as one file. *)

type _ t = A : [`X of int Missing_middle.u] t | B : [`X of int * int] t
let f : [`X of int Missing_middle.u] t -> unit = function A -> ()
