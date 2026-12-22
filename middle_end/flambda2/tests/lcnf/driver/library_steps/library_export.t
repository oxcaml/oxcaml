-lean-export-library writes the files of the exporter for each unit of a
library, and the list of the units, and compiles nothing. The files are
those that -lean-make-library writes for the same modules. Each line of
UNITS names a unit and the units on which it depends directly, which are
those of its .lean-deps file, and which earlier lines name. The command
fails as -lean-make-library does. An export is not a library.

The rule of small_export runs ocamlopt_lean -lean-export-library
small_export -lean-modules Init.Data.Repr. The library is small_library.

  $ library=../library/small_library
  $ expected=$(
  >   while read -r unit; do
  >     printf '%s\n' "$unit.lcnf" "$unit.lean-deps" "$unit.lean-main" \
  >       "$unit.mli"
  >   done < small_export/ORDER
  >   printf '%s\n' MADE-BY-OCAMLOPT ORDER UNITS VERSION
  >   (cd "$library" && find LcnfInterface.olean LcnfExport -type f)
  > )
  $ echo "$expected" | LC_ALL=C sort > expected.files
  $ (cd small_export && find . -type f | sed 's|^\./||' | LC_ALL=C sort) \
  >   > export.files
  $ diff expected.files export.files
  $ for file in $expected; do
  >   cmp "small_export/$file" "$library/$file"
  > done

Each line is checked against the .lean-deps file of its unit, which lists
modules. No name of a module of this library has an underscore.

  $ awk -v dir=small_export '
  >   {
  >     if ($1 !~ /^[A-Z][A-Za-z0-9_]*:$/) exit 1
  >     unit = substr($1, 1, length($1) - 1)
  >     expected = unit ":"
  >     file = dir "/" unit ".lean-deps"
  >     while ((getline line < file) > 0) {
  >       if (line ~ /^\(/) break
  >       if (line == "") continue
  >       gsub(/\./, "__", line)
  >       if (!(line in seen)) exit 1
  >       expected = expected " " line
  >     }
  >     if ($0 != expected) exit 1
  >     seen[unit] = 1
  >     units++
  >   }
  >   END { if (units == 0) exit 1 }' small_export/UNITS
  $ sed 's/:.*//' small_export/UNITS | LC_ALL=C sort > units.sorted
  $ LC_ALL=C sort small_export/ORDER | cmp - units.sorted
  $ mkdir exportfull
  $ echo file > exportfull/file
  $ ocamlopt_lean -lean-export-library exportfull -lean-modules Init.Prelude \
  >   > full.log 2>&1
  [2]
  $ grep -o -F 'exportfull exists and is not an empty directory' full.log
  exportfull exists and is not an empty directory
  $ ocamlopt_lean -lean-export-library exportnone > nomodules.log 2>&1
  [2]
  $ grep -o -F 'name the modules of the library with -lean-modules' \
  >   nomodules.log
  name the modules of the library with -lean-modules
  $ ocamlopt_lean -lean-export-library exportnone \
  >   -lean-modules Init.Prelude exportfull/file.ml > file.log 2>&1
  [2]
  $ grep -o -F -e \
  >   '-lean-export-library compiles no file given on the command' file.log
  -lean-export-library compiles no file given on the command
  $ ocamlopt_lean -Oclassic -lean-export-library exportnone \
  >   -lean-modules Init.Prelude > classic.log 2>&1
  [2]
  $ grep -o -F 'cannot be compiled in classic mode' classic.log
  cannot be compiled in classic mode
  $ ocamlopt_lean -lean-export-library exportnone \
  >   -lean-make-library exportnone -lean-modules Init.Prelude \
  >   > both.log 2>&1
  [2]
  $ grep -o -F -e \
  >   '-lean-make-library cannot be given with -lean-export-library' both.log
  -lean-make-library cannot be given with -lean-export-library
  $ test ! -e exportnone
  $ ls exportfull
  file
  $ printf 'prelude\ndef one : Nat := 1\n' > exportfull/One.lean
  $ ocamlopt_lean -lean-library small_export -c exportfull/One.lean \
  >   > one.log 2>&1
  [2]
  $ grep -o -F 'is not a complete Lean library' one.log
  is not a complete Lean library
