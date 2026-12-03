(* TEST
 flags = "-annot";
 compile_only = "true";
 setup-ocamlc.opt-build-env;
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 output = "annot_after_signature_error.annot";
 check-program-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/tool-ocaml-annot/annot_after_signature_error.ml. *)

(* The .annot file of a failed compilation has the types of the module
   types typed before the error, here of the expressions in the structure
   in [module type of]. *)
(* CR-someday: each annotation is listed twice. *)
module type S = sig
  include module type of struct let x = 1 end
end with type u = int
