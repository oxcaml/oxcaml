A Lean compilation and a link accept a search path given by manifests
(-I-manifest, -H-manifest). The modules that a module imports are then
found through the entries of the manifests only. The files of the module
Models.Shape are listed under the names Models.Shape.olean and
models__Shape.EXTENSION, and are kept under other names in a directory
that no option names. The module is found by a module that imports it,
through a visible entry, and by a module that needs it without importing
it, through a hidden entry. The link finds the unit, its object file and
its record through the manifest, and the program prints what Lean prints.
A manifest that lists the .olean file of a module without the other files
of its unit is rejected, as is a .cmx file that OxCaml would take from a
directory. A directory of -I comes before a hidden entry: a file of a
listed module that Lean, the driver or OxCaml would take from such a
directory is rejected, unless it is a copy of the listed file. The links
to the listed files are created whatever the characters of their names
and of the names of the files. A listed .olean file that does not exist
is reported by Lean, and a listed .lcnf file that does not exist by the
driver. A link that cannot be created is an error that names the link.
The directory of the links is removed when the command exits, whether or
not the compilation succeeded. The names that the manifests and -H-file
give to files are those that the load path reads.

  $ flags='-nocwd -O3 -lean-library ../small_library'
  $ summary='-lean-root src/use -o obj/summary.cmx -c src/use/Summary.lean'
  $ mkdir -p manifests/src/Models manifests/src/use manifests/obj \
  >   manifests/store manifests/bin manifests/ref/Models
  $ cd manifests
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
  $ cat > src/use/Summary.lean <<END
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

What Lean prints, from modules that Lean alone compiles.

  $ LEAN_PATH=ref "${LEAN:-lean}" --root=src -o ref/Models/Shape.olean \
  >   src/Models/Shape.lean
  $ LEAN_PATH=ref "${LEAN:-lean}" --root=src -o ref/Models/Report.olean \
  >   src/Models/Report.lean
  $ LEAN_PATH=ref "${LEAN:-lean}" --root=src/use -o ref/Summary.olean \
  >   src/use/Summary.lean
  $ LEAN_PATH=ref "${LEAN:-lean}" --run Run.lean > lean.out

  $ export MANIFEST_FILES_ROOT=.
  $ : > none.manifest
  $ ocamlopt_lean $flags -I-manifest none.manifest -lean-root src \
  >   -o obj/models__Shape.cmx -c src/Models/Shape.lean
  $ number=0
  $ for file in models__Shape.cmi models__Shape.cmx models__Shape.lean-deps \
  >     models__Shape.lcnf models__Shape.o models__Shape.lean-user \
  >     Models/Shape.olean; do
  >   number=$((number + 1))
  >   mv "obj/$file" "store/$number"
  >   echo "f $(echo "$file" | tr / .) store/$number" >> shape.manifest
  > done
  $ ocamlopt_lean $flags -I-manifest shape.manifest -lean-root src \
  >   -o obj/models__Report.cmx -c src/Models/Report.lean
  $ for file in models__Report.cmi models__Report.cmx \
  >     models__Report.lean-deps models__Report.lcnf Models/Report.olean; do
  >   echo "f $(echo "$file" | tr / .) obj/$file" >> report.manifest
  > done
  $ ocamlopt_lean $flags -I-manifest report.manifest \
  >   -H-manifest shape.manifest -lean-root src/use -o obj/summary.cmx \
  >   -c src/use/Summary.lean
  $ printf '%s\n' 'm shape shape.manifest' 'm report report.manifest' \
  >   'f summary.cmi obj/summary.cmi' 'f summary.cmx obj/summary.cmx' \
  >   > all.manifest
  $ ocamlopt_lean $flags -I-manifest all.manifest -o obj/main.cmx -c main.ml
  $ ocamlopt_lean $flags -I-manifest all.manifest models__Shape.cmx \
  >   ./obj/models__Report.cmx ./obj/summary.cmx ./obj/main.cmx \
  >   -o bin/manifests.exe
  $ bin/manifests.exe > manifests.out
  $ diff lean.out manifests.out

A module that no manifest lists is not found, although its files are in
the directory of the output.

  $ ocamlopt_lean $flags -I-manifest shape.manifest -lean-root src/use \
  >   -o obj/summary.cmx -c src/use/Summary.lean > unlisted.log 2>&1
  [2]
  $ grep -o 'of module Models.Report does not exist' unlisted.log
  of module Models.Report does not exist
  $ grep -v 'Report\.lean-deps' report.manifest > nodeps.manifest
  $ ocamlopt_lean $flags -I-manifest nodeps.manifest \
  >   -H-manifest shape.manifest -lean-root src/use -o obj/summary.cmx \
  >   -c src/use/Summary.lean > nodeps.log 2>&1
  [2]
  $ grep -o 'no manifest lists Models__Report.lean-deps' nodeps.log
  no manifest lists Models__Report.lean-deps
  $ grep -v 'Report\.cmx' report.manifest > nocmx.manifest
  $ ocamlopt_lean $flags -I obj -I-manifest nocmx.manifest \
  >   -H-manifest shape.manifest -lean-root src/use -o obj/summary.cmx \
  >   -c src/use/Summary.lean > nocmx.log 2>&1
  [2]
  $ grep -o -F 'which OxCaml finds in a directory (obj/models__Report.cmx)' \
  >   nocmx.log
  which OxCaml finds in a directory (obj/models__Report.cmx)

The directory other has another compilation of Models.Shape, and othercmx
only the .cmx file of that compilation, which OxCaml alone reads. The
directory copies has copies of the listed files.

  $ mkdir -p src2/Models other othercmx copies
  $ sed 's/w \* h + 1/w * h + 2/' src/Models/Shape.lean \
  >   > src2/Models/Shape.lean
  $ ocamlopt_lean $flags -I-manifest none.manifest -lean-root src2 \
  >   -o other/models__Shape.cmx -c src2/Models/Shape.lean
  $ ocamlopt_lean $flags -I other -I-manifest report.manifest \
  >   -H-manifest shape.manifest $summary > other.log 2>&1
  [2]
  $ grep -o 'for the Lean unit Models__Shape, Lean reads' other.log
  for the Lean unit Models__Shape, Lean reads
  $ cp other/models__Shape.cmx othercmx
  $ ocamlopt_lean $flags -I othercmx -I-manifest report.manifest \
  >   -H-manifest shape.manifest $summary > othercmx.log 2>&1
  [2]
  $ grep -o \
  >   'Models__Shape, OxCaml reads othercmx/models__Shape.cmx, which is not' \
  >   othercmx.log
  Models__Shape, OxCaml reads othercmx/models__Shape.cmx, which is not
  $ while read -r _ name path; do
  >   cp "$path" "copies/$name"
  > done < shape.manifest
  $ ocamlopt_lean $flags -I copies -I-manifest report.manifest \
  >   -H-manifest shape.manifest $summary

The record of a unit that a manifest names without its extension is
looked up through the manifests, as its object file is.

  $ grep -v 'Shape\.lean-user' shape.manifest > nouser.manifest
  $ ocamlopt_lean $flags -I-manifest nouser.manifest models__Shape.cmx \
  >   -o bin/nouser.exe > nouser.log 2>&1
  [2]
  $ grep -o 'models__Shape.lean-user is therefore looked up in the same' \
  >   nouser.log
  models__Shape.lean-user is therefore looked up in the same

A manifest that includes another twice, and itself, is read once. The
files of Models.Shape are given with -H-file. The .olean file of
Models.Report is listed by a visible entry and by a hidden entry that
names no file, and the visible entry is used. A hidden manifest that
does not exist is an error, although no file is looked up in it.

  $ printf '%s\n' 'm report report.manifest' 'm again report.manifest' \
  >   'm self twice.manifest' > twice.manifest
  $ echo 'f Models.Report.olean store/none' > shadowed.manifest
  $ hidden_files=
  $ while read -r _ name path; do
  >   hidden_files="$hidden_files -H-file $name:$path"
  > done < shape.manifest
  $ ocamlopt_lean $flags -I-manifest twice.manifest \
  >   -H-manifest shadowed.manifest $hidden_files $summary
  $ ocamlopt_lean $flags -I-manifest report.manifest \
  >   -H-manifest shape.manifest -H-manifest absent.manifest $summary \
  >   > absent.log 2>&1
  [2]
  $ grep -o 'absent.manifest: No such file' absent.log
  absent.manifest: No such file

The files of Models.Shape are in a directory whose name has a space and
a dollar sign, and the links are created in a temporary directory whose
name has a space.

  $ spaced='a b $x'
  $ mkdir -p "$spaced" 'tmp dir'
  $ cp store/* "$spaced"
  $ sed 's|store/|a\\ b\\ $x/|' shape.manifest > spaced.manifest
  $ export TMPDIR="$PWD/tmp dir"
  $ ocamlopt_lean $flags -I-manifest report.manifest \
  >   -H-manifest spaced.manifest $summary
  $ ocamlopt_lean $flags -I-manifest all.manifest models__Shape.cmx \
  >   ./obj/models__Report.cmx ./obj/summary.cmx ./obj/main.cmx \
  >   -o bin/spaced.exe
  $ bin/spaced.exe > spaced.out
  $ diff lean.out spaced.out
  $ sed 's|^f Models.Shape.olean .*|f Models.Shape.olean store/none|' \
  >   shape.manifest > dangling.manifest
  $ ocamlopt_lean $flags -I-manifest report.manifest \
  >   -H-manifest dangling.manifest $summary > dangling.log 2>&1
  [2]
  $ grep -o 'of module Models.Shape does not exist' dangling.log
  of module Models.Shape does not exist
  $ sed 's|^f models__Shape.lcnf .*|f models__Shape.lcnf store/none|' \
  >   shape.manifest > nolcnf.manifest
  $ ocamlopt_lean $flags -I-manifest report.manifest \
  >   -H-manifest nolcnf.manifest $summary > nolcnf.log 2>&1
  [2]
  $ grep -o 'for its file Models__Shape.lcnf, does not exist' nolcnf.log
  for its file Models__Shape.lcnf, does not exist

A name longer than a file system accepts for a file. The name is 300
zeros, which are not printed.

  $ long=$(printf '%0300d' 0)
  $ echo "f $long.lcnf store/none" > long.manifest
  $ ocamlopt_lean $flags -I-manifest report.manifest \
  >   -H-manifest shape.manifest -H-manifest long.manifest $summary \
  >   > long.log 2>&1
  [2]
  $ grep -o -F "$long.lcnf cannot be created (" long.log | sed "s/$long/NAME/"
  NAME.lcnf cannot be created (
  $ ls -A "$TMPDIR"
