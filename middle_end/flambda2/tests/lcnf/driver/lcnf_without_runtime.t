An LCNF file compiled without the directory of the Lean runtime in the
search path is an error, and the message explains how to add the
directory.

ocamlopt.opt is the compiler that ocamlopt_lean runs. It is run here without
the options that ocamlopt_lean adds.

  $ echo 'def value : Nat := 1' > Noruntime.lean
  $ ocamlopt_lean -O3 -I _lean -c Noruntime.lean
  $ cp _lean/Noruntime.lcnf .
  $ ocamlopt.opt -experimental-lean -O3 -c Noruntime.lcnf \
  >   > noruntime.log 2>&1
  [2]
  $ grep -o 'Cannot find the Lean runtime' noruntime.log
  Cannot find the Lean runtime
