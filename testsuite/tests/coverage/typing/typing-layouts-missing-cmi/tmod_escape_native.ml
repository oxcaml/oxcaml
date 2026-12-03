(* TEST
 readonly_files = "tmod_m.ml tmod_defs.ml";
 setup-ocamlc.opt-build-env;
 module = "tmod_m.ml";
 ocamlc.opt;
 module = "tmod_defs.ml";
 ocamlc.opt;
 script = "rm -f tmod_m.cmi";
 script;
 flags += " -I ocamlc.opt";
 module = "tmod_escape_native.ml";
 compile_only = "true";
 ocamlc_opt_exit_status = "0";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* From testsuite/tests/typing-layouts-missing-cmi/tmod_escape.ml (expect test):
   an item of it that reaches code that no other test in stage 1 reaches,
   compiled with ocamlc.opt, as oxpect can't run it: linking it needs the
   implementations of other units, which oxpect doesn't link. *)

(* The unboxed representation of [Tmod_m.s Tmod_defs.t] is [Tmod_m.s] under the
   constructor-local bound (a [Tmod] node). With tmod_m.cmi removed, expansion
   bottoms out at the missing cmi, and the fallback result must be a type with
   a usable cached kind (the [t] application itself), not the in-progress
   [Tmod] wrapper, whose kind can only be estimated as [any]. *)




(* Passing the value through works with or without the cmi. *)
let f x = Tmod_defs.mk x;;
