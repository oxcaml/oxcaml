(* TEST
 readonly_files = "universes_oxcaml.ml universes_upstream.ml";
 setup-ocamlc.byte-build-env;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe no_extensions -extension-universe alpha universes_oxcaml.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe alpha -extension-universe no_extensions universes_upstream.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe alpha -disable-all-extensions universes_upstream.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe alpha universes_upstream.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe no_extensions -extension mode universes_upstream.ml";
 ocamlc.byte;
*)

(* The universe [no_extensions] combines with the other options as every
   universe does: the last universe given is the one in effect, and enabling
   an extension that the universe does not allow is an error, which the last
   command checks without its message because the message has the path of the
   compiler. [-disable-all-extensions] is another spelling of the universe. *)
