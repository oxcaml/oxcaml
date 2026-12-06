(* TEST
 readonly_files = "member.ml pack_intf.mli";
 setup-ocamlopt.opt-build-env;
 script = "cp pack_intf.mli pack.mli";
 script;
 flags = "-for-pack Pack";
 module = "member.ml";
 ocamlopt.opt;
 module = "";
 flags = "-pack";
 program = "pack.cmx";
 all_modules = "member.cmx";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/packs/basic/pack_uncompiled_interface.ml.
   Copies of member.ml from testsuite/tests/packs/basic. *)

(* A pack with an interface needs the interface to be compiled first. *)
