(* TEST
 readonly_files = "universes_oxcaml.ml universes_upstream.ml universes_plain.ml universes_dollar.ml";
 setup-ocamlc.byte-build-env;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe upstream -extension-universe alpha universes_oxcaml.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe alpha -extension-universe upstream universes_upstream.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe upstream universes_plain.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe alpha -extension mode universes_plain.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe no_extensions -no-syntax-quotations universes_dollar.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe alpha universes_upstream.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe upstream_compatible universes_upstream.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe no_extensions universes_upstream.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe no_extensions -syntax-quotations universes_dollar.ml";
 ocamlc.byte;
 check-ocamlc.byte-output;
 commandline = "-nostdlib -I ${stdlib} -c -extension-universe upstream -extension mode universes_plain.ml";
 ocamlc.byte;
*)

(* The universe [upstream] combines with the other options as every universe
   does: the last universe given is the one in effect. No other universe has
   its rules for upstream source: not [upstream_compatible], and not
   [no_extensions], where quotation syntax is lexed unless
   [-no-syntax-quotations] is given.

   Enabling an extension that the universe does not allow is an error. The
   last command checks that, on a file that compiles in both universes, and
   without the message, because the message has the path of the compiler. *)
