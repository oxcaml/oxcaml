(* TEST
 flags = "-annot";
 compile_only = "true";
 setup-ocamlc.opt-build-env;
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 output = "annot_after_class_error.annot";
 check-program-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/tool-ocaml-annot/annot_after_class_error.ml. *)

(* The .annot file of a failed compilation has the types of the class
   expressions typed before the error. *)
class c = object method m = 1 end
class d = c 1
