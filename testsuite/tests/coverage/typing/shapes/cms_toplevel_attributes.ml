(* TEST
 readonly_files = "cms_attribute_intf.mli cms_no_attribute.mli \
                   cms_no_attribute.ml cms_empty.ml";
 flags = "-bin-annot-cms";
 setup-ocamlopt.opt-build-env;
 all_modules = "cms_attribute_intf.mli cms_no_attribute.mli \
                cms_no_attribute.ml cms_empty.ml \
                cms_toplevel_attributes.ml";
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/shapes/cms_toplevel_attributes.ml. *)

[@@@ocaml.text "With -bin-annot-cms, the attribute at the start of a unit, \
                if any, is saved for Merlin, which can't see the typed tree."]
