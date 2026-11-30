(* TEST
 readonly_files = "pack_member.ml pack_with_dynamic_default.mli \
                   pack_with_dynamic_default_test.reference";
 setup-ocamlc.byte-build-env;
 flags = "-extension layout_poly_alpha -for-pack Pack_with_dynamic_default";
 module = "pack_member.ml";
 ocamlc.byte;
 flags = "-extension layout_poly_alpha";
 module = "pack_with_dynamic_default.mli";
 ocamlc.byte;
 flags = "-extension layout_poly_alpha -pack";
 module = "";
 program = "pack_with_dynamic_default.cmo";
 all_modules = "pack_member.cmo";
 compiler_output = "pack_with_dynamic_default.output";
 ocamlc_byte_exit_status = "0";
 ocamlc.byte;
 compiler_reference = "pack_with_dynamic_default_test.reference";
 check-ocamlc.byte-output;
*)

(* The interface of the pack [Pack_with_dynamic_default] starts with
   [@@ dynamic], which says its items are dynamic by default but that the unit
   itself is static. Units created with [-pack] are always dynamic, so this
   must be rejected. *)
