(* TEST
 readonly_files = "depend_uses_dollar.ml";
 setup-ocamlc.byte-build-env;
 commandline = "-depend -modules -syntax-quotations -extension-universe no_extensions depend_uses_dollar.ml";
 ocamlc.byte;
 commandline = "-depend -modules -syntax-quotations -disable-all-extensions depend_uses_dollar.ml";
 ocamlc.byte;
 commandline = "-depend -modules -syntax-quotations depend_uses_dollar.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 set OCAMLPARAM = "_,disable-all-extensions=1";
 commandline = "-depend -modules -syntax-quotations depend_uses_dollar.ml";
 ocamlc_byte_exit_status = "0";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* ocamldep does not lex quotation syntax when the universe is
   [no_extensions], which both spellings of the option and OCAMLPARAM can
   set. *)
