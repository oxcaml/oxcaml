(* TEST
 readonly_files = "cmi_file_flag_native.mli";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 module = "cmi_file_flag_native.mli";
 ocamlopt.opt;
 flags = "-cmi-file cmi_file_flag_native.cmi";
 module = "cmi_file_flag_native.ml";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/cmi_file_flag_native.ml. *)

(* With -cmi-file, the implementation is checked against the given compiled
   interface, which is named in errors. *)
let x = "a"
