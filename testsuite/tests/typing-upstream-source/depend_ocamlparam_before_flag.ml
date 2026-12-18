(* TEST
 readonly_files = "depend_uses_dollar.ml";
 set OCAMLPARAM = "extension-universe=upstream,_";
 setup-ocamlc.byte-build-env;
 commandline = "-depend -modules -syntax-quotations depend_uses_dollar.ml";
 ocamlc.byte;
 commandline = "-depend -modules -syntax-quotations -extension-universe alpha depend_uses_dollar.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A setting placed before [_] in OCAMLPARAM is a default that the command
   line overrides. *)
