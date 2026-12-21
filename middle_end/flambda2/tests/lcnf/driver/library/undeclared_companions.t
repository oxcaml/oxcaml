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
