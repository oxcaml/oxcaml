(* TEST
(* The import table of a .cmi or .cmo lists the interfaces that the
   compilation read, with their CRCs, plus the units it only referred to
   (e.g. through a module alias, with -no-alias-deps), without a CRC. It does
   not list interfaces whose CRCs were only learned from the import tables of
   the interfaces that were read.

   B's interface mentions A. C reads B but not A, so C's tables don't list A.
   D reads both. E only aliases A.

   The consistency of every CRC seen is still checked: compiling D against a
   stale B (compiled against an older A) fails. C, which never reads A, is
   accepted in the same situation. *)

subdirectories = "v1 v2 b src";
setup-ocamlc.byte-build-env;

module = "v1/a.mli";
ocamlc.byte;
module = "v2/a.mli";
ocamlc.byte;

flags = "-I v1 -nocwd";
module = "b/b.mli";
ocamlc.byte;

flags = "-I v1 -I b -nocwd";
module = "src/c.ml";
ocamlc.byte;
module = "src/d.ml";
ocamlc.byte;
flags = "-I v1 -I b -nocwd -no-alias-deps";
module = "src/e.ml";
ocamlc.byte;

program = "src/c.cmi src/c.cmo src/d.cmi src/e.cmi";
ocamlobjinfo;
check-program-output;
{
  (* D reads A and B: a B compiled against another A is rejected. *)
  flags = "-I v2 -I b -nocwd";
  module = "src/d.ml";
  ocamlc_byte_exit_status = "2";
  ocamlc.byte;
  compiler_reference = "${test_source_directory}/stale.ocamlc.reference";
  check-ocamlc.byte-output;
}{
  (* C doesn't read A: the same stale B is accepted. *)
  flags = "-I v2 -I b -nocwd";
  module = "src/c.ml";
  ocamlc.byte;
}
*)
