The exporter is a Lean program in the standard library of an installed
compiler. A compiler that is not installed, as the one that the other
checks run, has no exporter there, and finds it in a directory of -I. An
installed compiler uses its own exporter, also where a directory of -I
has the files of an exporter. That directory could hold the exporter of
another compiler, whose output this compiler would then read.

The compiler is run as an installed one (see
library/installed_compiler.sh). The exporter of the directory other always
fails, and its program for -lean-deps prints one line.

  $ . ./library/installed_compiler.sh
  $ cp -R -L installed/lib/ocaml/lean_export other
  $ chmod -R u+w other
  $ printf '%s\n' 'def main : IO UInt32 := do' \
  >   '  IO.eprintln "the exporter of another compiler"' '  return 1' \
  >   > other/LcnfExport.lean
  $ printf '%s\n' 'def main (_ : List String) : IO UInt32 := do' \
  >   '  IO.println "the tools of another compiler"' '  return 0' \
  >   > other/LcnfDeps.lean
  $ printf '%s\n' prelude 'import Init.Prelude' 'def one : Nat := 1' \
  >   > One.lean
  $ ocamlopt -experimental-lean -O3 -I other -c One.lean
  $ ocamlopt -experimental-lean -I other -lean-deps One.lean
  One.lean: Init.Prelude

Without the tools in the standard library, those of -I are used.

  $ mv installed/lib/ocaml/lean_export saved
  $ ocamlopt -experimental-lean -I other -lean-deps One.lean
  the tools of another compiler
