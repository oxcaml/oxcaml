With -lean-library and no manifest, Lean looks for the modules of the user
in the directory of the output, then in the directories of -I. One of these
can be the directory of the sources of the exporter, which a compiler that
is not installed finds through -I. Lean takes the modules of the exporter
from the first directory that has a directory or a file of their name, and
their compiled files are in the library. No directory is left out of the
search for that reason: Lean is then given, in front of the others, a
directory of links to the compiled modules of the exporter in the library.

The compiler is run as an installed one (see installed_compiler.sh), and
tools is a copy of its exporter.

  $ . ./installed_compiler.sh
  $ mkdir -p search/tools search/build search/old search/clean search/out
  $ mkdir -p search/tmp
  $ cd search
  $ TMPDIR=$PWD/tmp
  $ export TMPDIR
  $ cp -R "$OCAMLLIB/lean_export/." tools
  $ chmod -R u+w tools
  $ library=$(cd ../small_library && pwd)
  $ compile () {
  >   ocamlopt -experimental-lean -O3 -lean-library "$library" "$@"
  > }
  $ link () { compile -I +unix -I +lean_runtime "$@"; }

The module is compiled beside its source, in the directory of the exporter.
An earlier compilation of it is in a directory of -I. The unit is that of
the source.

  $ printf '%s\n' prelude 'import Init.Data.Repr' \
  >   'def answer (n : Nat) : Nat := n + 1' > tools/Foo.lean
  $ compile -I tools -o build/Foo.cmx -c tools/Foo.lean
  $ printf '%s\n' prelude 'import Init.Data.Repr' \
  >   'def answer (n : Nat) : Nat := n + 2' > tools/Foo.lean
  $ compile -I tools -I build -c tools/Foo.lean
  $ cat > usefoo.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   let open Lean_types.Nat in
  >   print_endline (to_string (Foo.answer (of_int 40)))
  > END
  $ link -I tools tools/Foo.cmx usefoo.ml -o usefoo.exe
  $ ./usefoo.exe
  42

The output is named with -o in the directory of the exporter, and the
earlier compilation is in old. The same command with the output in another
directory gives the same program.

  $ printf '%s\n' prelude 'import Init.Data.Repr' \
  >   'def answer (n : Nat) : Nat := n' > old/Answer.lean
  $ printf '%s\n' prelude 'import Init.Data.Repr' \
  >   'def answer (n : Nat) : Nat := n + n' > Answer.lean
  $ cat > useanswer.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   let open Lean_types.Nat in
  >   print_endline (to_string (Answer.answer (of_int 21)))
  > END
  $ compile -c old/Answer.lean
  $ for dir in tools clean; do
  >   compile -I tools -I old -o $dir/Answer.cmx -c Answer.lean
  >   link -I $dir $dir/Answer.cmx useanswer.ml -o useanswer.exe
  >   ./useanswer.exe
  > done
  42
  42

A directory of -I that has the exporter is searched for the modules of the
user like any other. The two compilations of Choice have the same .cmi and
.cmx files. They are in first, which also has the exporter, and in later.
With both directories, the command is rejected, as it is for two
directories without the exporter. With first alone, the unit is compiled
against the module of first.

  $ mkdir first later
  $ printf '%s\n' prelude 'import Init.Data.Repr' \
  >   '@[inline] def choose (_x _y : Nat) := _x' > first/Choice.lean
  $ sed 's/:= _x/:= _y/' first/Choice.lean > later/Choice.lean
  $ printf '%s\n' prelude 'import Choice' \
  >   'def pick (a b : Nat) := choose a b' > Use.lean
  $ cat > usepick.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   let open Lean_types.Nat in
  >   print_endline (to_string (Use.pick (of_int 42) (of_int 21)))
  > END
  $ for dir in first later; do
  >   (cd $dir && compile -opaque -c Choice.lean)
  > done
  $ cmp first/Choice.cmi later/Choice.cmi
  $ cmp first/Choice.cmx later/Choice.cmx
  $ cp -R tools/LcnfExport tools/LcnfExport.lean tools/LcnfInterface.lean \
  >   tools/LcnfDeps.lean first
  $ compile -I first -I later -o out/Use.cmx -c Use.lean > both.log 2>&1
  [2]
  $ grep -o 'which is compiled in both first and later' both.log
  which is compiled in both first and later
  $ mv first/Choice.cmx saved.cmx
  $ compile -I first -I later -o out/Use.cmx -c Use.lean > both.log 2>&1
  [2]
  $ grep -o 'which is compiled in both first and later' both.log
  which is compiled in both first and later
  $ mv saved.cmx first/Choice.cmx
  $ for dir in first later; do
  >   compile -I $dir -o out/Use.cmx -c Use.lean
  >   link -I out out/Use.cmx usepick.ml -o usepick.exe
  >   ./usepick.exe
  > done
  42
  21

The directory of the exporter can be named twice, in two ways.

  $ ln -s tools via
  $ twice () {
  >   compile "$@" -o out/Answer.cmx -c Answer.lean && echo compiled
  > }
  $ twice -I tools -I tools/
  compiled
  $ twice -I ./tools -I tools
  compiled
  $ twice -I tools -I "$PWD/tools"
  compiled
  $ twice -I via -I tools
  compiled
  $ twice -I tools -H via
  compiled

The directory of links is made only when a searched directory has a
directory or a file named after a module of the exporter. It is removed
when the command exits.

  $ compile -verbose -I tools -o out/Answer.cmx -c Answer.lean 2>&1 \
  >   | grep -c 'LEAN_PATH=.[^:]*ocamlopt-lean-exporter[^:]*:out:'
  2
  $ compile -verbose -I old -o out/Answer.cmx -c Answer.lean 2>&1 \
  >   | grep -c 'ocamlopt-lean-exporter'
  0
  [1]
  $ ls tmp | grep -c 'ocamlopt-lean-exporter'
  0
  [1]
