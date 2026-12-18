(* TEST
 readonly_files = "depend_uses_keywords.ml";
 setup-ocamlc.byte-build-env;
 commandline = "-depend -modules -extension-universe no_extensions depend_uses_keywords.ml";
 ocamlc.byte;
 commandline = "-depend -modules -disable-all-extensions depend_uses_keywords.ml";
 ocamlc.byte;
 commandline = "-depend -modules depend_uses_keywords.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 set OCAMLPARAM = "_,disable-all-extensions=1";
 commandline = "-depend -modules depend_uses_keywords.ml";
 ocamlc_byte_exit_status = "0";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* ocamldep reads a file as upstream source when the universe is
   [no_extensions], which both spellings of the option and OCAMLPARAM can
   set. *)
