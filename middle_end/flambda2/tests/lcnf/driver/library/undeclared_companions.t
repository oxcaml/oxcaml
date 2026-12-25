With -lean-library but without -lean-module, a file with the name of one
that Lean writes for a file under module is not an output of the command.
It is neither removed nor replaced, even when the compilation fails.

  $ mkdir libcomp
  $ echo original > libcomp/Comp.ir
  $ printf 'prelude\nimport Init.Data.Repr\ndef n : Nat := "x"\n' \
  >   > libcomp/Comp.lean
  $ ocamlopt_lean -O3 -lean-library small_library -c libcomp/Comp.lean \
  >   > failing.log 2>&1
  [2]
  $ grep -o -F 'libcomp/Comp.ir already exists' failing.log
  libcomp/Comp.ir already exists
  $ printf 'prelude\nimport Init.Data.Repr\ndef n : Nat := 1\n' \
  >   > libcomp/Comp.lean
  $ ocamlopt_lean -O3 -lean-library small_library -c libcomp/Comp.lean \
  >   > passing.log 2>&1
  [2]
  $ grep -o -F 'libcomp/Comp.ir already exists' passing.log
  libcomp/Comp.ir already exists
  $ cat libcomp/Comp.ir
  original
  $ rm libcomp/Comp.ir
  $ ocamlopt_lean -O3 -lean-library small_library -c libcomp/Comp.lean

A symbolic link at such a path is not an output either, also where its
target does not exist: Lean would replace the link. The command fails
before it writes anything. The target of the first link is the record of
the unit, which the command would create.

  $ mkdir links
  $ ln -s Comp.lean-user links/Comp.ir
  $ ocamlopt_lean -O3 -lean-library small_library -o links/Comp.cmx \
  >   -c libcomp/Comp.lean > link.log 2>&1
  [2]
  $ grep -o -F 'links/Comp.ir already exists' link.log
  links/Comp.ir already exists
  $ ls links
  Comp.ir
  $ readlink links/Comp.ir
  Comp.lean-user

The same holds for a file under module, for which Lean writes the four
files. With -lean-module the four files are outputs, and the link is
replaced as a file is.

  $ printf '%s\n' module prelude 'public import Init.Data.Repr' \
  >   'public def n : Nat := 1' > libcomp/Mod.lean
  $ ln -s ../absent/Mod.ir links/Mod.ir
  $ ocamlopt_lean -O3 -lean-library small_library -o links/Mod.cmx \
  >   -c libcomp/Mod.lean > link.log 2>&1
  [2]
  $ grep -o -F 'links/Mod.ir already exists' link.log
  links/Mod.ir already exists
  $ readlink links/Mod.ir
  ../absent/Mod.ir
  $ ls links | grep -c '^Mod\.'
  1
  $ ocamlopt_lean -O3 -lean-library small_library -lean-module \
  >   -o links/Mod.cmx -c libcomp/Mod.lean
  $ test -f links/Mod.ir && test ! -L links/Mod.ir
  $ test ! -e absent
