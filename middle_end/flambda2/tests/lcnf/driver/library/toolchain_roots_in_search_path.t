With -lean-library, Lean looks for a module in the directory of the
output, the current directory, the directories of -I and the library,
then in its own toolchain. It takes all the modules of a root from the
first directory that has a directory or an .olean file named after the
root. A searched directory with such an entry for a root of the toolchain
would hide the modules of the toolchain. If it had compiled modules, Lean
would read another build of them than the one from which the units of the
library were compiled. The command fails before Lean runs, and writes
nothing.

  $ mkdir -p roots/src roots/build roots/other/Lean
  $ cd roots
  $ printf '%s\n' prelude 'import Init.Data.Repr' \
  >   'def answer (n : Nat) : Nat := n + 2' > src/Foo.lean
  $ compile () {
  >   ocamlopt_lean -O3 -lean-library ../small_library "$@" \
  >     -o build/Foo.cmx -c src/Foo.lean
  > }
  $ compile -I other > root.log 2>&1
  [2]
  $ grep -o 'the directory other, which is searched for Lean modules' \
  >   root.log
  the directory other, which is searched for Lean modules
  $ grep -o 'has a directory or an .olean file named Lean\.' root.log
  has a directory or an .olean file named Lean.
  $ ls build
  $ compile

The current directory is searched unless -nocwd is given. The entry can
be a file.

  $ : > Init.olean
  $ compile > root.log 2>&1
  [2]
  $ grep -o 'the directory \., which is searched for Lean modules' root.log
  the directory ., which is searched for Lean modules
  $ grep -o 'named Init\.' root.log
  named Init.
  $ compile -nocwd

With manifests, Lean finds the modules of the user through the entries
alone. An entry for a module of such a root is rejected in the same way.

  $ export MANIFEST_FILES_ROOT=.
  $ for name in Std.Extra.olean Std__Extra.lean-deps Std__Extra.lcnf \
  >     Std__Extra.cmi Std__Extra.cmx; do
  >   echo "f $name store/$name"
  > done > std.manifest
  $ compile -nocwd -I-manifest std.manifest > root.log 2>&1
  [2]
  $ grep -o 'a manifest lists the .olean file of a module' root.log
  a manifest lists the .olean file of a module
  $ grep -o 'whose name starts with Std\.' root.log
  whose name starts with Std.
