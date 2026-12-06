(* TEST
 flags = "-annot -typing-recovery";
 compile_only = "true";
 setup-ocamlc.opt-build-env;
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 output = "annot_with_typing_recovery.annot";
 check-program-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/tool-ocaml-annot/annot_with_typing_recovery.ml. *)

(* With typing recovery, the .annot file of a failed compilation has the
   types of the whole file. The erroneous expression is an identifier
   without definition, of the expected type. *)
let x : string = 1
let y = x
