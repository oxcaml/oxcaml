(* TEST
 readonly_files = "saved_locations_lib.ml saved_docs_lib.ml";
 setup-ocamlc.opt-build-env;
 flags = "-no-keep-locs -legacy-mode-syntax";
 module = "saved_locations_lib.ml";
 ocamlc.opt;
 flags = "-keep-docs -legacy-mode-syntax";
 module = "saved_docs_lib.ml";
 ocamlc.opt;
 flags = "";
 flags += " -I ocamlc.opt";
 module = "saved_locations_no_keep_locs.ml";
 compile_only = "true";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/saved_locations.ml, an expect test. *)

(* An interface saved with [-no-keep-locs] has no locations: errors don't
   point at its declarations. *)

(* Compiled rather than run with oxpect: the test refers to another compilation unit, which oxpect can't link. *)

module M : sig val x : string end = Saved_locations_lib


(* Saved with its documentation and, by default, its locations *)
