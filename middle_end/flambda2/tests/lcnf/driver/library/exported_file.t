The exporter imports the module that it exports by its name, and Lean looks
for that name in its search path. With -lean-library, the driver names the
.olean file that Lean has just written for the module, and the exporter
fails unless Lean loads the module from that file. The driver puts the
directory of that file first in the search path. Here the exporter is run
with a search path in which an earlier compilation of the module comes
first. It names both files, and writes nothing.

The compiler is run as an installed one (see installed_compiler.sh).

  $ . ./installed_compiler.sh
  $ mkdir -p exported/old exported/new exported/out
  $ cd exported
  $ printf '%s\n' prelude 'import Init.Data.Repr' \
  >   'def answer (n : Nat) : Nat := n' > old/Answer.lean
  $ printf '%s\n' prelude 'import Init.Data.Repr' \
  >   'def answer (n : Nat) : Nat := n + n' > Answer.lean
  $ ocamlopt -experimental-lean -O3 -lean-library ../small_library \
  >   -c old/Answer.lean
  $ ocamlopt -experimental-lean -O3 -lean-library ../small_library \
  >   -o new/Answer.cmx -c Answer.lean
  $ export_answer () {
  >   LEAN_PATH=old:new:../small_library "${LEAN:-lean}" --run \
  >     "$OCAMLLIB/lean_export/LcnfExport.lean" --only out/Answer.lcnf \
  >     --olean "$1" --library ../small_library --known old --known new \
  >     Answer
  > }
  $ export_answer new/Answer.olean > exported.log 2>&1
  [1]
  $ grep -o 'module Answer was compiled into [^,]*' exported.log
  module Answer was compiled into new/Answer.olean
  $ grep -o 'Lean finds the module of that name at [^,]*' exported.log
  Lean finds the module of that name at old/Answer.olean
  $ ls out

The same command exports the module when the file is the one that Lean
finds. The two paths are compared with symbolic links resolved.

  $ ln -s old link
  $ for olean in old/Answer.olean link/Answer.olean; do
  >   export_answer $olean
  >   ls out
  >   rm out/*
  > done
  Answer.lcnf
  Answer.lean-deps
  Answer.lean-loaded
  Answer.lean-main
  Answer.lcnf
  Answer.lean-deps
  Answer.lean-loaded
  Answer.lean-main

For a file under module, Lean reads four more files beside the .olean
file, and takes their paths from the path at which it finds that file,
before links are resolved. Two compilations of a module can have the same
.olean file and differ in the others. Here the directory that comes first
has a link to the .olean file of the command, beside the other files of
the earlier compilation. The exporter fails for the first of these that
is not the file of the command.

  $ rm -r old new
  $ mkdir old new
  $ for version in old new; do
  >   printf '%s\n' module prelude 'public import Init.Data.Repr' \
  >     "@[noinline] public def answer (_ : Unit) : String := \"$version\"" \
  >     > Answer.lean
  >   ocamlopt -experimental-lean -O3 -lean-library ../small_library \
  >     -lean-module -o $version/Answer.cmx -c Answer.lean
  > done
  $ cmp old/Answer.olean new/Answer.olean
  $ cmp -s old/Answer.ir new/Answer.ir
  [1]
  $ rm old/Answer.olean
  $ ln -s ../new/Answer.olean old/Answer.olean
  $ export_answer new/Answer.olean > exported.log 2>&1
  [1]
  $ grep -o 'which is the same file, and reads [^ ]* beside it' exported.log
  which is the same file, and reads old/Answer.olean.server beside it
  $ grep -o 'which is not [^ ]*\. The export would have code' exported.log
  which is not new/Answer.olean.server. The export would have code
  $ ls out
