The record of versions of a Lean directory identifies the compiler, so
that a directory filled by another build of the compiler is rejected.

  $ mkdir -p otherbuild/_lean
  $ cp _lean/MADE-BY-OCAMLOPT otherbuild/_lean
  $ sed 's/^compiler .*/compiler 0123456789abcdef0123456789abcdef/' \
  >   _lean/VERSION > otherbuild/_lean/VERSION
  $ cmp -s _lean/VERSION otherbuild/_lean/VERSION
  [1]
  $ echo 'def x : Nat := 1' > otherbuild/Probe.lean
  $ (cd otherbuild && ocamlopt_lean -O3 -c Probe.lean) > probe.log 2>&1
  [2]
  $ grep -o '_lean/VERSION records' probe.log
  _lean/VERSION records
