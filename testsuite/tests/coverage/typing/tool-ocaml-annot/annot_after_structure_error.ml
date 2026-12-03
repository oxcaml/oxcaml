(* TEST
 flags = "-annot";
 compile_only = "true";
 setup-ocamlc.opt-build-env;
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 output = "annot_after_structure_error.annot";
 check-program-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/tool-ocaml-annot/annot_after_structure_error.ml. *)

(* The .annot file of a failed compilation has the types of the structure
   items typed before the error. *)
module M = struct let x = 1 end
type t = int t
