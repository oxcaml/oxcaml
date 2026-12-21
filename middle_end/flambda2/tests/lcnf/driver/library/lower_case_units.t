The files of a unit can be named with a lower-case first letter, as a
build system that names object files as dune does names them. A module
compiled with -o models__Shape.cmx has every file of its unit under that
name. The unit is then found by a module that imports its module, by
OxCaml code and by the link, and the program prints what Lean prints. The
.olean file is named after the module, whatever the name of the output.
A directory that has a file of a unit under both names is rejected.

  $ mkdir -p lower/src/Models lower/obj lower/use lower/bin
  $ cd lower
  $ cat > src/Models/Shape.lean <<END
  > prelude
  > import Init.Data.Repr
  > def area (w h : Nat) : Nat := w * h + 1
  > END
  $ cat > src/Models/Report.lean <<END
  > prelude
  > import Models.Shape
  > import Init.Data.Repr
  > def report : String :=
  >   Std.Format.pretty (repr [area 3 4, area 50000000000 6])
  > END
  $ cat > use/Summary.lean <<END
  > prelude
  > import Models.Report
  > import Init.Data.Repr
  > def summary : String := Std.Format.pretty (repr [report, report])
  > END
  $ cat > main.ml <<END
  > let () =
  >   Lean_program.start ();
  >   print_endline Summary.summary
  > END
  $ cat > Run.lean <<END
  > import Summary
  > def main : IO Unit := IO.println summary
  > END
  $ ocamlopt_lean -O3 -lean-library ../small_library -lean-root src \
  >   -o obj/models__Shape.cmx -c src/Models/Shape.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -lean-root src \
  >   -o obj/models__Report.cmx -c src/Models/Report.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -I obj \
  >   -o use/summary.cmx -c use/Summary.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -I use -c main.ml
  $ ocamlopt_lean -O3 -lean-library ../small_library obj/models__Shape.cmx \
  >   obj/models__Report.cmx use/summary.cmx main.cmx -o bin/lower.exe

The files of the units have the names of the outputs.

  $ find obj use -type f | LC_ALL=C sort
  obj/Models/Report.olean
  obj/Models/Shape.olean
  obj/models__Report.cmi
  obj/models__Report.cmx
  obj/models__Report.lcnf
  obj/models__Report.lean-deps
  obj/models__Report.lean-user
  obj/models__Report.mli
  obj/models__Report.o
  obj/models__Shape.cmi
  obj/models__Shape.cmx
  obj/models__Shape.lcnf
  obj/models__Shape.lean-deps
  obj/models__Shape.lean-user
  obj/models__Shape.mli
  obj/models__Shape.o
  use/Summary.lean
  use/Summary.olean
  use/summary.cmi
  use/summary.cmx
  use/summary.lcnf
  use/summary.lean-deps
  use/summary.lean-user
  use/summary.mli
  use/summary.o

The program prints what Lean prints.

  $ bin/lower.exe > lower.out
  $ LEAN_PATH=obj:use "${LEAN:-lean}" --run Run.lean > lean.out
  $ diff lean.out lower.out

Only the case of the first letter can differ from the name of the unit.

  $ ocamlopt_lean -O3 -lean-library ../small_library -lean-root src \
  >   -o obj/Models__shape.cmx -c src/Models/Shape.lean > case.log 2>&1
  [2]
  $ grep -o -F -e 'or -o models__Shape.cmx, or no -o), not Models__shape' \
  >   case.log
  or -o models__Shape.cmx, or no -o), not Models__shape

On a file system that does not distinguish case, a directory cannot have
a file of a unit under both names, and the case is skipped.

  $ if ! [ -e obj/MODELS__SHAPE.LEAN-DEPS ]; then
  >   cp obj/models__Shape.lean-deps obj/Models__Shape.lean-deps
  >   ocamlopt_lean -O3 -lean-library ../small_library -I obj \
  >     -o use/summary.cmx -c use/Summary.lean > both.log 2>&1
  >   [ $? = 2 ] || echo "the compilation did not exit with status 2"
  >   grep -q 'obj contains both Models__Shape.lean-deps and models__Shape' \
  >     both.log || echo "the diagnostic does not name the two files"
  > fi
  $ cd ..

Without -lean-library, the outputs of the unit have the name of -o too.
A module that imports the module finds them, and the entry point runs
main. The first compilation creates the Lean directory.

  $ mkdir lowercache
  $ echo 'def word : String := "lower case"' > lowercache/Lowbase.lean
  $ printf 'import Lowbase\ndef main : IO Unit := IO.println word\n' \
  >   > lowercache/Lowmain.lean
  $ ocamlopt_lean -O3 -I _lean -c -o lowercache/lowbase.cmx \
  >   lowercache/Lowbase.lean
  $ ocamlopt_lean -O3 -I _lean -I lowercache -c -o lowercache/lowmain.cmx \
  >   lowercache/Lowmain.lean
  $ LC_ALL=C ls lowercache
  Lowbase.lean
  Lowmain.lean
  lowbase.cmi
  lowbase.cmx
  lowbase.o
  lowmain.cmi
  lowmain.cmx
  lowmain.o
  $ ocamlopt_lean -O3 -I _lean lowercache/lowbase.cmx lowercache/lowmain.cmx \
  >   -o lowmain.exe
  $ ./lowmain.exe
  lower case
