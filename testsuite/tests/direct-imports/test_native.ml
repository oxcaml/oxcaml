(* TEST
(* As in test.ml, for the interface table of a .cmx. *)

subdirectories = "v1 b src";
native-compiler;
setup-ocamlopt.byte-build-env;

module = "v1/a.mli";
ocamlopt.byte;
flags = "-I v1 -nocwd";
module = "b/b.mli";
ocamlopt.byte;
flags = "-I v1 -I b -nocwd -w -58";
module = "src/c.ml";
ocamlopt.byte;
module = "src/d.ml";
ocamlopt.byte;

program = "-no-code -no-approx src/c.cmx src/d.cmx";
ocamlobjinfo;
check-program-output;
*)
