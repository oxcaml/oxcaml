(* TEST
 flags = "-annot";
 compile_only = "true";
 setup-ocamlc.opt-build-env;
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 output = "annot_after_pattern_error.annot";
 check-program-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/tool-ocaml-annot/annot_after_pattern_error.ml. *)

(* The .annot file of a failed compilation has the types of the patterns
   typed before the error: here, those of the first case. *)
(* CR-someday: the types of [x] and [y] are listed twice. *)
let f = function (x, y) -> x | 1 -> 0
