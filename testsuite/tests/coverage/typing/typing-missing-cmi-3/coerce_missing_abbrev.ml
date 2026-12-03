(* TEST
 readonly_files = "hidden.ml reveal.ml";
 setup-ocamlc.opt-build-env;
 module = "hidden.ml";
 ocamlc.opt;
 module = "reveal.ml";
 ocamlc.opt;
 script = "rm -f hidden.cmi";
 script;
 module = "coerce_missing_abbrev.ml";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 compiler_reference = "${test_source_directory}/coerce_missing_abbrev.compilers.reference";
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-missing-cmi-3/coerce_missing_abbrev.ml. *)

(* [Reveal.t] is [Hidden.t], and the cmi of [Hidden] is missing, so nothing
   is known about [Hidden.t] (which is [int]) and it is not a subtype of
   [int]. *)
let h (x : Reveal.t) = (x :> int)
