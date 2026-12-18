(* TEST
 readonly_files = "universes_oxcaml.ml universes_upstream.ml";
 setup-ocamlc.byte-build-env;
 {
   set OCAMLPARAM = "_,extension-universe=no_extensions";
   commandline = "-nostdlib -I ${stdlib} -c -extension-universe alpha universes_upstream.ml";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   set OCAMLPARAM = "_,extension-universe=alpha";
   commandline = "-nostdlib -I ${stdlib} -c -extension-universe no_extensions universes_oxcaml.ml";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   set OCAMLPARAM = "extension-universe=no_extensions,_";
   commandline = "-nostdlib -I ${stdlib} -c universes_upstream.ml";
   ocamlc.byte;
   commandline = "-nostdlib -I ${stdlib} -c -extension-universe alpha universes_oxcaml.ml";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   set OCAMLPARAM = "disable-all-extensions=1,_,extension-universe=alpha";
   commandline = "-nostdlib -I ${stdlib} -c universes_oxcaml.ml";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }
*)

(* [extension-universe] in OCAMLPARAM sets any universe, so OCAMLPARAM can
   leave [no_extensions] as well as enter it. After [_] it overrides the
   command line, and before [_] the command line overrides it. *)
