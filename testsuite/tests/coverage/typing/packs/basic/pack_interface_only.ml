(* TEST
 readonly_files = "types_only.mli values_only.mli";
 setup-ocamlopt.opt-build-env;
 flags = "-for-pack Pack";
 module = "types_only.mli";
 ocamlopt.opt;
 module = "values_only.mli";
 ocamlopt.opt;
 {
   (* A unit without an implementation can be packed if it needs no code. *)
   module = "";
   flags = "-pack";
   program = "pack.cmx";
   all_modules = "types_only.cmi";
   ocamlopt.opt;
 }{
   (* But one that declares values needs its implementation. *)
   module = "";
   flags = "-pack";
   program = "pack.cmx";
   all_modules = "values_only.cmi";
   ocamlopt_opt_exit_status = "2";
   ocamlopt.opt;
   check-ocamlopt.opt-output;
 }
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/packs/basic/pack_interface_only.ml. *)
