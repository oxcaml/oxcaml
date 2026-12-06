(* TEST
 readonly_files = "pack_static_member.ml pack_static.mli";
 setup-ocamlc.opt-build-env;
 flags = "-extension layout_poly_alpha -for-pack Pack_static";
 module = "pack_static_member.ml";
 ocamlc.opt;
 flags = "-extension layout_poly_alpha";
 module = "pack_static.mli";
 ocamlc.opt;
 flags = "-extension layout_poly_alpha -pack";
 module = "";
 program = "pack_static.cmo";
 all_modules = "pack_static_member.cmo";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* The interface of a pack can't start with [@@ static] (or [@@ dynamic]): a
   unit made with -pack has no static half. As
   testsuite/tests/layout_poly/module_dynamic/pack_with_static_default_test.ml,
   with ocamlc.opt, whose coverage is recorded. *)
