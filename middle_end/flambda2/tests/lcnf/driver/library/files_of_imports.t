With -lean-library, a compilation records the digests of the files that it
writes for its module, in the .lean-deps file of the unit. A compilation
that needs the module is rejected unless the files that Lean, the driver
and OxCaml read for the module are those files. The check covers a .cmx
file that OxCaml takes from a directory of -I, which it searches before the
directory of the output; an .olean file that a later compilation replaced;
a .lean-deps file without the record; and a record of an earlier version of
the compiler. The units of the library have no such record, also when the
library is given with -I (see interface_of_library_unit.t for the check of
their .cmi files). The link compares the
compilation that a unit needs of another with the record of the unit that
it is given. The check also covers a module that Lean loaded and that no
.lean-deps file names, because Lean inlined all of its code that is used.
Two units that need two compilations of one module are not linked together,
also when the unit of that module is not given. A module is not compiled
against a module that was itself compiled against another compilation of a
third than the one found.

  $ report="-lean-root src -o obj/models__Report.cmx"
  $ report="$report -c src/Models/Report.lean"
  $ rm -rf imports
  $ mkdir -p imports/src/Models imports/obj imports/old imports/installed
  $ cat > imports/src/Models/Shape.lean <<END
  > prelude
  > import Init.Data.Repr
  > @[noinline] def area (w h : Nat) : Nat := w * h + 1
  > @[inline] def perimeter (w h : Nat) : Nat := w + h + 1
  > END
  $ cat > imports/src/Models/Report.lean <<END
  > prelude
  > import Models.Shape
  > import Init.Data.Repr
  > def report (n : Nat) : String :=
  >   Std.Format.pretty (repr [area n 4, perimeter n 4])
  > END

A change of a source file replaces the file, as an editor does.

  $ edit() {
  >   sed "$1" "$2" > edited.lean && mv edited.lean "$2"
  > }

An earlier compilation of Models.Shape, installed as the files of an OxCaml
library are.

  $ (cd imports && ocamlopt_lean -O3 -lean-library ../small_library \
  >   -lean-root src -o old/models__Shape.cmx -c src/Models/Shape.lean)
  $ cp imports/old/models__Shape.cmi imports/old/models__Shape.cmx \
  >   imports/installed
  $ edit 's/h + 1/h + 2/' imports/src/Models/Shape.lean
  $ (cd imports && ocamlopt_lean -O3 -lean-library ../small_library \
  >   -lean-root src -o obj/models__Shape.cmx -c src/Models/Shape.lean)
  $ (cd imports && ocamlopt_lean -O3 -lean-library ../small_library \
  >   -I installed $report) > installed.log 2>&1
  [2]
  $ grep -o -F 'for the Lean unit Models__Shape, OxCaml reads installed/' \
  >   installed.log
  for the Lean unit Models__Shape, OxCaml reads installed/
  $ (cd imports && ocamlopt_lean -O3 -lean-library ../small_library \
  >   -I ../small_library $report)

A compilation under the other name of the unit fails after Lean has
replaced the .olean file. The files of the earlier compilation are not used
with that .olean file. On a file system that does not distinguish case, a
directory cannot have a file of a unit under both names, and the case is
skipped.

  $ edit 's/h + 2/h + 3/' imports/src/Models/Shape.lean
  $ if ! [ -e imports/obj/MODELS__SHAPE.LEAN-DEPS ]; then
  >   (cd imports && ocamlopt_lean -O3 -lean-library ../small_library \
  >     -lean-root src -o obj/Models__Shape.cmx -c src/Models/Shape.lean) \
  >     > other_name.log 2>&1
  >   [ $? = 2 ] || echo "the compilation did not exit with status 2"
  >   grep -q -F 'contains both Models__Shape.lean-deps and models__Shape' \
  >     other_name.log || echo "the diagnostic does not name the two files"
  >   rm imports/obj/Models__Shape.*
  >   (cd imports && ocamlopt_lean -O3 -lean-library ../small_library \
  >     $report) > replaced.log 2>&1
  >   [ $? = 2 ] || echo "the compilation did not exit with status 2"
  >   grep -q -F \
  >     'Models__Shape, Lean reads obj/Models/Shape.olean, which is' \
  >     replaced.log || echo "the diagnostic does not name the .olean file"
  > fi
  $ (cd imports && ocamlopt_lean -O3 -lean-library ../small_library \
  >   -lean-root src -o obj/models__Shape.cmx -c src/Models/Shape.lean)
  $ (cd imports && ocamlopt_lean -O3 -lean-library ../small_library $report)

The record of a unit that an earlier version of the compiler compiled has
no version, or another one. The interface of such a unit can give other
types to its values than this compiler would: unit was once the type of the
token of an action and of a type parameter, for which a client passed (),
and an action that a client supplies was once a function with no
conversion. A compilation that needs the unit is rejected, and the message
asks for the module to be compiled again.

  $ cp imports/obj/models__Shape.lean-deps imports/Shape.lean-deps.orig
  $ grep -c '^ (version [0-9]*)$' imports/obj/models__Shape.lean-deps
  1
  $ for change in '/^ (version /d' 's/^ (version .*)$/ (version 4)/'; do
  >   sed "$change" imports/Shape.lean-deps.orig > imports/Shape.lean-deps
  >   mv imports/Shape.lean-deps imports/obj/models__Shape.lean-deps
  >   (cd imports && ocamlopt_lean -O3 -lean-library ../small_library \
  >     $report) > old_version.log 2>&1
  >   echo "exit $?"
  >   grep -o -F 'the record of the Lean unit Models__Shape, does not' \
  >     old_version.log
  >   grep -o -F 'compiler: compile the module of the unit again' \
  >     old_version.log
  > done
  exit 2
  the record of the Lean unit Models__Shape, does not
  compiler: compile the module of the unit again
  exit 2
  the record of the Lean unit Models__Shape, does not
  compiler: compile the module of the unit again
  $ mv imports/Shape.lean-deps.orig imports/obj/models__Shape.lean-deps
  $ (cd imports && ocamlopt_lean -O3 -lean-library ../small_library $report)

The file of the dependencies of a unit without the record of its files.

  $ sed '/^(digests/,$d' imports/obj/models__Shape.lean-deps \
  >   > imports/models__Shape.lean-deps
  $ mv imports/models__Shape.lean-deps imports/obj
  $ (cd imports && ocamlopt_lean -O3 -lean-library ../small_library \
  >   $report) > no_record.log 2>&1
  [2]
  $ grep -o -F 'does not record the files that the compilation of the unit' \
  >   no_record.log
  does not record the files that the compilation of the unit

Under -opaque, two compilations of a module with different code have the
same .cmi and .cmx files. The files of the first are kept elsewhere, as
those of an installed library are. A module that is compiled against the
second, whose code Lean inlines, is not linked with the object file of the
first.

  $ mkdir -p imports/opaque imports/kept
  $ (cd imports && ocamlopt_lean -O3 -lean-library ../small_library -opaque \
  >   -lean-root src -o opaque/models__Shape.cmx -c src/Models/Shape.lean)
  $ cp imports/opaque/models__Shape.cmi imports/opaque/models__Shape.cmx \
  >   imports/opaque/models__Shape.o imports/opaque/models__Shape.lean-user \
  >   imports/kept
  $ edit 's/h + 3/h + 4/' imports/src/Models/Shape.lean
  $ (cd imports && ocamlopt_lean -O3 -lean-library ../small_library -opaque \
  >   -lean-root src -o opaque/models__Shape.cmx -c src/Models/Shape.lean)
  $ (cd imports && ocamlopt_lean -O3 -lean-library ../small_library -I kept \
  >   -lean-root src -o opaque/models__Report.cmx -c src/Models/Report.lean)
  $ (cd imports && ocamlopt_lean -O3 -lean-library ../small_library \
  >   kept/models__Shape.cmx opaque/models__Report.cmx -o opaque/kept.exe) \
  >   > kept.log 2>&1
  [2]
  $ grep -o -F \
  >   'another compilation of the Lean module of unit Models__Shape' kept.log
  another compilation of the Lean module of unit Models__Shape
  $ (cd imports && ocamlopt_lean -O3 -lean-library ../small_library \
  >   opaque/models__Shape.cmx opaque/models__Report.cmx -o opaque/linked.exe)

Lean inlines all the code of Fast that Inl uses, so no .lean-deps file
names Fast. Inl imports Fast through All. The directory of the output has
an earlier compilation of Fast, which Lean reads, and the directory lib the
current one, which OxCaml reads.

  $ mkdir -p imports/inl/src imports/inl/obj imports/inl/lib
  $ cat > imports/inl/src/Fast.lean <<END
  > prelude
  > import Init.Data.Repr
  > @[inline] def fast (n : Nat) : Nat := n + 1
  > @[noinline] def slow (n : Nat) : Nat := n + 1
  > END
  $ printf 'prelude\nimport Fast\n' > imports/inl/src/All.lean
  $ printf '%s\n' prelude 'import All' 'import Init.Data.Repr' \
  >   'def viaInline (n : Nat) : Nat := fast n' > imports/inl/src/Inl.lean
  $ (cd imports/inl && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -o obj/fast.cmx -c src/Fast.lean)
  $ edit 's/n + 1/n + 2/' imports/inl/src/Fast.lean
  $ (cd imports/inl && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -o lib/fast.cmx -c src/Fast.lean)
  $ (cd imports/inl && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -o lib/all.cmx -c src/All.lean)
  $ (cd imports/inl && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -I lib -o obj/inl.cmx \
  >   -c src/Inl.lean) > inl_cmi.log 2>&1
  [2]
  $ grep -o -F 'for the Lean unit Fast, OxCaml reads lib/fast.cmi, which is' \
  >   inl_cmi.log
  for the Lean unit Fast, OxCaml reads lib/fast.cmi, which is

The files of the unit of the earlier compilation are removed, and its
.olean file is left. The files are named one by one: on a file system that
does not distinguish case, fast.* is also Fast.olean.

  $ for extension in cmi cmx lcnf lean-deps lean-user mli o; do
  >   rm "imports/inl/obj/fast.$extension"
  > done
  $ (cd imports/inl && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -I lib -o obj/inl.cmx \
  >   -c src/Inl.lean) > inl_olean.log 2>&1
  [2]
  $ grep -o -F 'for the Lean unit Fast, Lean reads obj/Fast.olean, which is' \
  >   inl_olean.log
  for the Lean unit Fast, Lean reads obj/Fast.olean, which is
  $ rm imports/inl/obj/Fast.olean
  $ (cd imports/inl && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -I lib -o lib/inl.cmx -c src/Inl.lean)
  $ sed '/^(/,$d' imports/inl/lib/inl.lean-deps | grep -q Fast
  [1]
  $ grep -q '^needs Fast ' imports/inl/lib/inl.lean-user

Two modules are compiled against two compilations of Fast, all of whose
code Lean inlines into each. The link is not given the unit of Fast, which
no code refers to.

  $ mkdir -p imports/two/obj
  $ printf '%s\n' prelude 'import Init.Data.Repr' \
  >   '@[inline] def fast (n : Nat) : Nat := n + 1' > imports/two/Fast.lean
  $ printf '%s\n' prelude 'import Fast' 'import Init.Data.Repr' \
  >   'def first (n : Nat) : Nat := fast n' > imports/two/First.lean
  $ printf '%s\n' prelude 'import Fast' 'import Init.Data.Repr' \
  >   'def second (n : Nat) : Nat := fast n' > imports/two/Second.lean
  $ (cd imports/two && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -o obj/fast.cmx -c Fast.lean)
  $ (cd imports/two && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -I obj -o obj/first.cmx -c First.lean)
  $ edit 's/n + 1/n + 2/' imports/two/Fast.lean
  $ (cd imports/two && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -o obj/fast.cmx -c Fast.lean)
  $ (cd imports/two && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -I obj -o obj/second.cmx \
  >   -c Second.lean)
  $ (cd imports/two && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library ./obj/first.cmx ./obj/second.cmx \
  >   -o two.exe) > two.log 2>&1
  [2]
  $ grep -o -F 'two compilations of the Lean module of unit Fast' two.log
  two compilations of the Lean module of unit Fast
  $ (cd imports/two && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -I obj -o obj/first.cmx -c First.lean)
  $ (cd imports/two && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library ./obj/first.cmx ./obj/second.cmx \
  >   -o two.exe)

A record whose line of the compilation has the form of an earlier version
of the compiler is rejected: its lines need not name every compilation that
the unit needs. The record is kept beside it, and put back afterwards.

  $ cp imports/two/obj/first.lean-user imports/two/obj/first.lean-user.orig
  $ edit 's/^compilation [0-9]* /compilation /' \
  >   imports/two/obj/first.lean-user
  $ (cd imports/two && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library ./obj/first.cmx ./obj/second.cmx \
  >   -o two.exe) > old_record.log 2>&1
  [2]
  $ grep -o -F 'It was written by another version of the compiler' \
  >   old_record.log
  It was written by another version of the compiler
  $ mv imports/two/obj/first.lean-user.orig imports/two/obj/first.lean-user

Mid is compiled against a first compilation of Fast, whose code Lean
inlines into Mid. Fast is compiled again. A module that imports both would
contain the first code of Fast, inlined through Mid, and call the second.

  $ mkdir -p imports/stale/obj
  $ printf '%s\n' prelude 'import Init.Data.Repr' \
  >   '@[inline] def fast (n : Nat) : Nat := n + 1' \
  >   '@[noinline] def slow (n : Nat) : Nat := n + 1' > imports/stale/Fast.lean
  $ printf '%s\n' prelude 'import Fast' 'import Init.Data.Repr' \
  >   '@[inline] def mid (n : Nat) : Nat := fast n' > imports/stale/Mid.lean
  $ printf '%s\n' prelude 'import Mid' 'import Fast' 'import Init.Data.Repr' \
  >   'def use (n : Nat) : Nat := mid n + slow n' > imports/stale/Use.lean
  $ (cd imports/stale && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -o obj/fast.cmx -c Fast.lean)
  $ (cd imports/stale && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -I obj -o obj/mid.cmx -c Mid.lean)
  $ edit 's/n + 1/n + 2/' imports/stale/Fast.lean
  $ (cd imports/stale && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -o obj/fast.cmx -c Fast.lean)
  $ (cd imports/stale && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -I obj -o obj/use.cmx -c Use.lean) \
  >   > stale.log 2>&1
  [2]
  $ grep -o -F 'the Lean unit Mid was compiled against another compilation' \
  >   stale.log
  the Lean unit Mid was compiled against another compilation
  $ (cd imports/stale && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -I obj -o obj/mid.cmx -c Mid.lean)
  $ (cd imports/stale && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -I obj -o obj/use.cmx -c Use.lean)

A compilation with the same inputs writes the same .lean-deps file, which
names the compilations that it needs and has the digests of its files.

  $ cp imports/stale/obj/use.lean-deps imports/stale/use.lean-deps.first
  $ (cd imports/stale && ocamlopt_lean -nocwd -O3 \
  >   -lean-library ../../small_library -I obj -o obj/use.cmx -c Use.lean)
  $ cmp imports/stale/obj/use.lean-deps imports/stale/use.lean-deps.first

Two modules whose names differ in the case of their first letter have one
unit. A module that loads both through other modules is rejected, as one
that imports both is. On a file system that does not distinguish Fast.lean
from fast.lean, the case is skipped.

  $ mkdir -p imports/same/a imports/same/b imports/same/z
  $ printf '%s\n' prelude 'import Init.Data.Repr' \
  >   '@[inline] def up (n : Nat) := n + 1' > imports/same/Fast.lean
  $ printf '%s\n' prelude 'import Init.Data.Repr' \
  >   '@[inline] def down (n : Nat) := n + 2' > imports/same/fast.lean
  $ printf 'prelude\nimport Fast\n' > imports/same/Up.lean
  $ printf 'prelude\nimport fast\n' > imports/same/Down.lean
  $ printf '%s\n' prelude 'import Up' 'import Down' 'import Init.Data.Repr' \
  >   'def pair (n : Nat) := (up n, down n)' > imports/same/Both.lean
  $ if [ "$(ls imports/same | grep -c -i '^fast.lean$')" = 2 ]; then
  >   (cd imports/same && ocamlopt_lean -nocwd -O3 \
  >     -lean-library ../../small_library -o a/Fast.cmx -c Fast.lean)
  >   (cd imports/same && ocamlopt_lean -nocwd -O3 \
  >     -lean-library ../../small_library -o b/Fast.cmx -c fast.lean)
  >   (cd imports/same && ocamlopt_lean -nocwd -O3 \
  >     -lean-library ../../small_library -o a/Up.cmx -c Up.lean)
  >   (cd imports/same && ocamlopt_lean -nocwd -O3 \
  >     -lean-library ../../small_library -o b/Down.cmx -c Down.lean)
  >   (cd imports/same && ocamlopt_lean -nocwd -O3 \
  >     -lean-library ../../small_library -I a -I b -o z/Both.cmx \
  >     -c Both.lean) > same.log 2>&1
  >   [ $? = 2 ] || echo "the compilation did not exit with status 2"
  >   grep -q -F 'both map to the OxCaml unit Fast' same.log \
  >     || echo "the diagnostic does not name the unit"
  > fi
