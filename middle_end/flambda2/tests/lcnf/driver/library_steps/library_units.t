-lean-library-unit compiles one unit of an export, and writes its .cmi,
.cmx and object files and its record at the output prefix. The compiled
files depend only on the unit and on the units on which it depends: two
compilations give the same files, whatever the names of the outputs and
whether the other units are found in a directory or through manifests. A
unit is not compiled before a unit on which it depends. A file that is not
a unit of an export, an output that is not named after the unit, an output
in a complete library, a command that links, a mode that does not apply to
Lean files and an export made by another compiler are rejected.

The rule of small_units compiles each unit of small_export twice (see
compile_units.sh): into steps/obj, and into steps/low under its lower-case
name. steps/levels lists the units in the order of their compilation, and
steps/written the files of the export that the compilations wrote: there
must be none.

  $ expected=$(
  >   while read -r unit; do
  >     printf '%s\n' "$unit.cmi" "$unit.cmx" "$unit.lean-unit" "$unit.o"
  >   done < small_export/ORDER | LC_ALL=C sort
  > )
  $ echo "$expected" > expected.files
  $ (cd steps/obj && find . -type f | sed 's|^\./||' | LC_ALL=C sort) \
  >   > obj.files
  $ diff expected.files obj.files
  $ while read -r _ unit lower; do
  >   for extension in cmi cmx lean-unit o; do
  >     cmp "steps/obj/$unit.$extension" "steps/low/$lower.$extension"
  >   done
  > done < steps/levels
  $ cat steps/written
  $ mkdir unitalone
  $ ocamlopt_lean -c -lean-library-unit -o unitalone/Init__Core.cmx \
  >   small_export/Init__Core.lcnf > alone.log 2>&1
  [2]
  $ grep -o -F \
  >   'the unit depends on the unit Init__Prelude, and Init__Prelude' \
  >   alone.log
  the unit depends on the unit Init__Prelude, and Init__Prelude

A manifest that lists a file that does not exist: nothing is written.

  $ printf 'f %s\n' "Init__Prelude.cmi steps/obj/Init__Prelude.cmi" \
  >   "Init__Prelude.cmx unitalone/absent.cmx" > unitalone.manifest
  $ MANIFEST_FILES_ROOT=. ocamlopt_lean -c -nocwd -lean-library-unit \
  >   -I-manifest unitalone.manifest -o unitalone/Init__Core.cmx \
  >   small_export/Init__Core.lcnf > absent.log 2>&1
  [2]
  $ grep -o -F \
  >   'the unit depends on the unit Init__Prelude, and Init__Prelude' \
  >   absent.log
  the unit depends on the unit Init__Prelude, and Init__Prelude
  $ ocamlopt_lean -c -lean-library-unit -o unitalone/Prelude.cmx \
  >   small_export/Init__Prelude.lcnf > name.log 2>&1
  [2]
  $ grep -o -F \
  >   'the output of the unit Init__Prelude must be named after it' name.log
  the output of the unit Init__Prelude must be named after it
  $ ocamlopt_lean -lean-library-unit -o unitalone/Init__Prelude.cmx \
  >   small_export/Init__Prelude.lcnf > link.log 2>&1
  [2]
  $ grep -o -F 'is not a program: give -c' link.log
  is not a program: give -c
  $ ocamlopt_lean -Oclassic -c -lean-library-unit \
  >   -o unitalone/Init__Prelude.cmx small_export/Init__Prelude.lcnf \
  >   > classic.log 2>&1
  [2]
  $ grep -o -F 'cannot be compiled in classic mode' classic.log
  cannot be compiled in classic mode
  $ printf 'prelude\ndef one : Nat := 1\n' > unitalone/One.lean
  $ ocamlopt_lean -c -lean-library-unit unitalone/One.lean > one.log 2>&1
  [2]
  $ grep -o -F -e '-lean-library-unit compiles the .lcnf file of a unit' \
  >   one.log
  -lean-library-unit compiles the .lcnf file of a unit
  $ rm unitalone/One.lean

A library has the files of an export. The compiled files of a unit are not
written into it, with or without -o. The library is a copy of
small_library that can be written.

  $ cp -R -L ../library/small_library library
  $ chmod -R u+w library
  $ cksum library/Init__Prelude.* > unitalone.before
  $ ocamlopt_lean -c -lean-library-unit library/Init__Prelude.lcnf \
  >   > inlibrary.log 2>&1
  [2]
  $ grep -o -F 'would be in the Lean library library' inlibrary.log
  would be in the Lean library library
  $ ocamlopt_lean -c -lean-library-unit -o library/Init__Prelude.cmx \
  >   small_export/Init__Prelude.lcnf > tolibrary.log 2>&1
  [2]
  $ grep -o -F 'would be in the Lean library library' tolibrary.log
  would be in the Lean library library
  $ cksum library/Init__Prelude.* > unitalone.after
  $ cmp unitalone.before unitalone.after
  $ cp small_export/Init__Prelude.lcnf unitalone/Init__Prelude.lcnf
  $ ocamlopt_lean -c -lean-library-unit unitalone/Init__Prelude.lcnf \
  >   > noexport.log 2>&1
  [2]
  $ grep -o -F 'unitalone is not a complete export of a Lean library' \
  >   noexport.log
  unitalone is not a complete export of a Lean library

The export is copied as files that can be written.

  $ cp -R -L small_export unitexport
  $ chmod -R u+w unitexport
  $ cp unitexport/Init__Prelude.lcnf unitexport/Other.lcnf
  $ ocamlopt_lean -c -lean-library-unit -o unitalone/Other.cmx \
  >   unitexport/Other.lcnf > other.log 2>&1
  [2]
  $ grep -o -F 'Other is not a unit of the export unitexport' other.log
  Other is not a unit of the export unitexport

A file of a unit on which the unit depends is missing from the export.

  $ rm unitexport/Init__Prelude.lean-deps
  $ ocamlopt_lean -c -lean-library-unit -I steps/obj \
  >   -o unitalone/Init__Core.cmx unitexport/Init__Core.lcnf \
  >   > nodeps.log 2>&1
  [2]
  $ grep -o -F 'unitexport/Init__Prelude.lean-deps does not exist' nodeps.log
  unitexport/Init__Prelude.lean-deps does not exist
  $ cp small_export/Init__Prelude.lean-deps unitexport
  $ sed 's/^compiler .*/compiler another/' small_export/VERSION \
  >   > unitexport/VERSION
  $ ocamlopt_lean -c -lean-library-unit -o unitalone/Init__Prelude.cmx \
  >   unitexport/Init__Prelude.lcnf > version.log 2>&1
  [2]
  $ grep -o -F 'The export unitexport was made with a version of Lean' \
  >   version.log
  The export unitexport was made with a version of Lean
  $ ls unitalone
  Init__Prelude.lcnf
