(* TEST
 readonly_files = "member.ml pack_intf.mli";
 setup-ocamlopt.opt-build-env;
 script = "cp pack_intf.mli pack.mli";
 script;
 flags = "-for-pack Pack";
 module = "member.ml";
 ocamlopt.opt;
 flags = "";
 module = "pack.mli";
 ocamlopt.opt;
 module = "";
 flags = "-pack";
 program = "pack.cmx";
 all_modules = "member.cmx";
 ocamlopt.opt;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/packs/basic/pack_with_interface.ml.
   Copies of member.ml from testsuite/tests/packs/basic. *)

(* A pack with a compiled interface is checked against it. *)
