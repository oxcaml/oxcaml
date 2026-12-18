(* TEST
 readonly_files = "depend_uses_keywords.ml";
 set OCAMLPARAM = "disable-all-extensions=1,_";
 setup-ocamlc.byte-build-env;
 commandline = "-depend -modules depend_uses_keywords.ml";
 ocamlc.byte;
 commandline = "-depend -modules -extension-universe alpha depend_uses_keywords.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A setting placed before [_] in OCAMLPARAM is a default that the command
   line overrides. *)
