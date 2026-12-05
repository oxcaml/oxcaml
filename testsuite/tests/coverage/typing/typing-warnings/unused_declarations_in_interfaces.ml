(* TEST
 readonly_files = "udi_interface.mli";
 flags = "-w +37+38+69";
 setup-ocamlc.opt-build-env;
 module = "udi_interface.mli";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-warnings/unused_declarations_in_interfaces.ml. *)

(* Constructors, fields and extension constructors declared in an interface
   aren't reported as unused. *)
