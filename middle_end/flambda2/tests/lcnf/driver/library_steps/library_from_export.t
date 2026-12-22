-lean-make-library with -lean-from-export makes a library from an export
and the compiled files of its units. It makes the same library whether the
files are found in a directory or through a manifest, under either name of
a unit. The library has the files that the library made in one process
has, with the same units in its archive, in the same order. A program
compiled against either library prints what Lean prints. The command fails,
and writes nothing, if a unit is not compiled, if its files are not those
that its compilation wrote, if it was compiled from another export, if it
was compiled against other files of a unit than those found, or if the
export was changed after it was made.

The export is small_export, and the library made in one process is
small_library. The rule of small_units compiles each unit of the export
twice (see compile_units.sh): into steps/obj, and into steps/low under its
lower-case name. steps/levels lists the units.

  $ from='-lean-from-export small_export'
  $ library=../library/small_library
  $ ocamlopt_lean -lean-make-library steps/lib $from -I steps/obj
  $ while read -r _ unit lower; do
  >   for extension in cmi cmx lean-unit o; do
  >     echo "f $lower.$extension steps/low/$lower.$extension"
  >   done
  > done < steps/levels > steps/manifests/all
  $ export MANIFEST_FILES_ROOT=.
  $ ocamlopt_lean -nocwd -lean-make-library steps/lowlib $from \
  >   -I-manifest steps/manifests/all
  $ diff -r steps/lib steps/lowlib
  $ (cd steps/lib && find . -type f | sed 's|^\./||' | LC_ALL=C sort) \
  >   > lib.files
  $ (cd "$library" && find . -type f | sed 's|^\./||' | LC_ALL=C sort) \
  >   > library.files
  $ diff library.files lib.files
  $ ar t steps/lib/lean_lib.a > lib.units
  $ ar t "$library/lean_lib.a" | diff - lib.units
  $ mkdir -p steps/use
  $ cat > steps/use/Squares.lean <<END
  > prelude
  > import Init.Data.Repr
  > def squares : String :=
  >   Std.Format.pretty (repr [3 * 3, 40000000000 * 40000000000])
  > END
  $ cat > steps/use/main.ml <<END
  > let () =
  >   Lean_program.start ();
  >   print_endline Squares.squares
  > END
  $ cat > steps/use/Run.lean <<END
  > import Squares
  > def main : IO Unit := IO.println squares
  > END
  $ for library in steps/lib "$library"; do
  >   use=steps/use/$(basename "$library")
  >   mkdir "$use"
  >   ocamlopt_lean -lean-library "$library" -o "$use/Squares.cmx" \
  >     -c steps/use/Squares.lean
  >   ocamlopt_lean -I "$use" -o "$use/main.cmx" -c steps/use/main.ml
  >   ocamlopt_lean -lean-library "$library" "$use/Squares.cmx" \
  >     "$use/main.cmx" -o "$use/squares.exe"
  >   "$use/squares.exe" > "$use/squares.out"
  >   LEAN_PATH=$use "${LEAN:-lean}" --run steps/use/Run.lean \
  >     > "$use/lean.out"
  >   diff "$use/lean.out" "$use/squares.out"
  > done

A unit that is not compiled, and one whose compilation did not finish.

  $ cp -R steps/obj fromstale
  $ rm fromstale/Init__Core.cmx
  $ ocamlopt_lean -lean-make-library fromexport $from -I fromstale \
  >   > nocmx.log 2>&1
  [2]
  $ grep -o -F 'Init__Core.cmx is in none of the directories' nocmx.log
  Init__Core.cmx is in none of the directories
  $ rm fromstale/Init__Core.lean-unit
  $ ocamlopt_lean -lean-make-library fromexport $from -I fromstale \
  >   > norecord.log 2>&1
  [2]
  $ grep -o -F 'The unit Init__Core of the export small_export is not' \
  >   norecord.log
  The unit Init__Core of the export small_export is not
  $ cp steps/obj/Init__Core.cmx fromstale
  $ : > fromstale/Init__Core.lean-unit
  $ ocamlopt_lean -lean-make-library fromexport $from -I fromstale \
  >   > unfinished.log 2>&1
  [2]
  $ grep -o -F 'The last compilation of the unit Init__Core did not finish' \
  >   unfinished.log
  The last compilation of the unit Init__Core did not finish

A file that a manifest lists and that does not exist.

  $ sed 's|steps/low/init__Core.cmx|steps/low/absent.cmx|' \
  >   steps/manifests/all > steps/manifests/dangling
  $ ocamlopt_lean -nocwd -lean-make-library fromexport $from \
  >   -I-manifest steps/manifests/dangling > dangling.log 2>&1
  [2]
  $ grep -o -F 'Init__Core.cmx is in none of the directories' dangling.log
  Init__Core.cmx is in none of the directories

Files that are not those of the compilation.

  $ cp steps/obj/Init__Core.lean-unit fromstale
  $ echo >> fromstale/Init__Core.o
  $ ocamlopt_lean -lean-make-library fromexport $from -I fromstale \
  >   > changed.log 2>&1
  [2]
  $ grep -o -F 'are not the files that its compilation wrote' changed.log
  are not the files that its compilation wrote

A unit that was compiled again, with other options, after the units that
depend on it.

  $ cp -R steps/obj frommixed
  $ ocamlopt_lean -c -opaque -lean-library-unit \
  >   -o frommixed/Init__Prelude.cmx small_export/Init__Prelude.lcnf
  $ ocamlopt_lean -lean-make-library fromexport $from -I frommixed \
  >   > mixed.log 2>&1
  [2]
  $ grep -o -F 'was compiled against a version of the unit Init__Prelude' \
  >   mixed.log
  was compiled against a version of the unit Init__Prelude

A unit compiled from another export. The export is copied as files that
can be written.

  $ cp -R -L small_export fromother
  $ chmod -R u+w fromother
  $ echo >> fromother/Init__Core.lcnf
  $ ocamlopt_lean -lean-make-library fromexport \
  >   -lean-from-export fromother -I steps/obj > other.log 2>&1
  [2]
  $ grep -o -F \
  >   'The unit Init__Core was not compiled from the export fromother' \
  >   other.log
  The unit Init__Core was not compiled from the export fromother

An export that was changed: it lacks a file of a unit, a compiled module of
the exporter or the mark of the driver, its list of units lacks a unit or
names a unit that the export does not have, or a unit has lost its
dependencies.

  $ cp small_export/Init__Core.lcnf fromother
  $ rm fromother/Init__Core.lean-main
  $ ocamlopt_lean -lean-make-library fromexport \
  >   -lean-from-export fromother -I steps/obj > nomain.log 2>&1
  [2]
  $ grep -o -F 'fromother/Init__Core.lean-main does not exist' nomain.log
  fromother/Init__Core.lean-main does not exist
  $ cp small_export/Init__Core.lean-main fromother
  $ rm fromother/LcnfInterface.olean
  $ ocamlopt_lean -lean-make-library fromexport \
  >   -lean-from-export fromother -I steps/obj > noolean.log 2>&1
  [2]
  $ grep -o -F 'fromother/LcnfInterface.olean does not exist' noolean.log
  fromother/LcnfInterface.olean does not exist
  $ cp small_export/LcnfInterface.olean fromother
  $ rm fromother/MADE-BY-OCAMLOPT
  $ ocamlopt_lean -lean-make-library fromexport \
  >   -lean-from-export fromother -I steps/obj > nomark.log 2>&1
  [2]
  $ grep -o -F 'fromother/MADE-BY-OCAMLOPT does not exist' nomark.log
  fromother/MADE-BY-OCAMLOPT does not exist
  $ ocamlopt_lean -c -lean-library-unit -o fromstale/Init__Prelude.cmx \
  >   fromother/Init__Prelude.lcnf > nomarkunit.log 2>&1
  [2]
  $ grep -o -F 'fromother/MADE-BY-OCAMLOPT does not exist' nomarkunit.log
  fromother/MADE-BY-OCAMLOPT does not exist
  $ cp small_export/MADE-BY-OCAMLOPT fromother
  $ sed '/^Init__Data__Repr:/d' small_export/UNITS > fromother/UNITS
  $ ocamlopt_lean -lean-make-library fromexport \
  >   -lean-from-export fromother -I steps/obj > nounit.log 2>&1
  [2]
  $ grep -o -F 'fromother/UNITS does not list the units of fromother/ORDER' \
  >   nounit.log
  fromother/UNITS does not list the units of fromother/ORDER
  $ cp small_export/UNITS fromother
  $ : > fromother/Init__Coe.lean-deps
  $ ocamlopt_lean -lean-make-library fromexport \
  >   -lean-from-export fromother -I steps/obj > nodeps.log 2>&1
  [2]
  $ grep -o -F 'fromother/UNITS does not list the units of fromother/ORDER' \
  >   nodeps.log
  fromother/UNITS does not list the units of fromother/ORDER
  $ cp small_export/Init__Coe.lean-deps fromother
  $ sed '/^Init__Prelude$/d' small_export/ORDER > fromother/ORDER
  $ ocamlopt_lean -lean-make-library fromexport \
  >   -lean-from-export fromother -I steps/obj > noorder.log 2>&1
  [2]
  $ grep -o -F 'depends on the unit Init__Prelude, which fromother/ORDER' \
  >   noorder.log
  depends on the unit Init__Prelude, which fromother/ORDER
  $ cp small_export/ORDER fromother

An export that is not complete, or that was made by another compiler.

  $ rm fromother/UNITS
  $ ocamlopt_lean -lean-make-library fromexport \
  >   -lean-from-export fromother -I steps/obj > incomplete.log 2>&1
  [2]
  $ grep -o -F 'fromother is not a complete export of a Lean library' \
  >   incomplete.log
  fromother is not a complete export of a Lean library
  $ cp small_export/UNITS fromother
  $ echo 'lean another version' >> fromother/VERSION
  $ ocamlopt_lean -lean-make-library fromexport \
  >   -lean-from-export fromother -I steps/obj > version.log 2>&1
  [2]
  $ grep -o -F 'The export fromother was made with a version of Lean' \
  >   version.log
  The export fromother was made with a version of Lean
  $ ocamlopt_lean -lean-make-library fromexport $from \
  >   -lean-modules Init.Prelude -I steps/obj > modules.log 2>&1
  [2]
  $ grep -o -F -e '-lean-modules cannot be given with -lean-from-export' \
  >   modules.log
  -lean-modules cannot be given with -lean-from-export
  $ ocamlopt_lean $from -c steps/use/Squares.lean > compile.log 2>&1
  [2]
  $ grep -o -F -e '-lean-from-export only applies with -lean-make-library' \
  >   compile.log
  -lean-from-export only applies with -lean-make-library
  $ ocamlopt_lean -Oclassic -lean-make-library fromexport $from \
  >   -I steps/obj > classic.log 2>&1
  [2]
  $ grep -o -F 'cannot be compiled in classic mode' classic.log
  cannot be compiled in classic mode
  $ test ! -e fromexport
