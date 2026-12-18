(* TEST
 readonly_files = "depend_uses_keywords.ml";
 setup-ocamlc.byte-build-env;
 commandline = "-depend -modules -upstream-source depend_uses_keywords.ml";
 ocamlc.byte;
 commandline = "-depend -modules depend_uses_keywords.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 set OCAMLPARAM = "_,upstream-source=1";
 commandline = "-depend -modules depend_uses_keywords.ml";
 ocamlc_byte_exit_status = "0";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* ocamldep honors the flag and OCAMLPARAM. *)
