(* TEST
 readonly_files = "universes_oxcaml.ml universes_upstream.ml universes_plain.ml";
 setup-ocamlc.byte-build-env;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe no_extensions -extension-universe alpha universes_oxcaml.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe alpha -extension-universe no_extensions universes_upstream.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe alpha -disable-all-extensions universes_upstream.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe no_extensions universes_plain.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe alpha -extension mode universes_plain.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe alpha universes_upstream.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe upstream_compatible universes_upstream.ml";
 ocamlc.byte;
 check-ocamlc.byte-output;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe no_extensions -extension mode universes_plain.ml";
 ocamlc.byte;
*)

(* The universe [no_extensions] combines with the other options as every
   universe does: the last universe given is the one in effect, and
   [-disable-all-extensions] is another spelling of it. No other universe has
   its rules for upstream source, [upstream_compatible] included.

   Enabling an extension that the universe does not allow is an error. The
   last command checks that, on a file that compiles in both universes, and
   without the message, because the message has the path of the compiler. *)
