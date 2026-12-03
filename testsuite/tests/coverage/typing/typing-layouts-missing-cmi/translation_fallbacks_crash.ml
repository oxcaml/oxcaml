(* TEST
 ocamlrunparam = "b=0";
 flags = "-extension layouts_alpha";
 readonly_files = "fallback_a.ml fallback_b.ml";
 setup-ocamlc.opt-build-env;
 module = "fallback_a.ml";
 ocamlc.opt;
 module = "fallback_b.ml";
 ocamlc.opt;
 script = "rm -f fallback_a.cmi";
 script;
 flags += " -I ocamlc.opt";
 module = "translation_fallbacks_crash.ml";
 compile_only = "true";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-missing-cmi/translation_fallbacks.ml, an expect test. *)

(* From translation_fallbacks.ml (see there): the compiler fails, which oxpect can't record as it compiles the test as one file. *)

let l (x : Fallback_b.mixed2) = x


(* Type errors explain that the type is abstract. *)
