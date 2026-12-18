(* TEST
 readonly_files = "depend_uses_dollar.ml";
 setup-ocamlc.byte-build-env;
 commandline = "-depend -modules -syntax-quotations -extension-universe upstream depend_uses_dollar.ml";
 ocamlc.byte;
 commandline = "-depend -modules -syntax-quotations depend_uses_dollar.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 set OCAMLPARAM = "_,extension-universe=upstream";
 commandline = "-depend -modules -syntax-quotations depend_uses_dollar.ml";
 ocamlc_byte_exit_status = "0";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* ocamldep does not lex quotation syntax when the universe is [upstream],
   which the option and OCAMLPARAM can set. *)
