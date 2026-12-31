A module compiled in two directories of the search path is not imported,
since Lean and OxCaml might each choose a different one of the two.

  $ mkdir -p libdup/dupi libdup/dupo
  $ cd libdup
  $ for dir in dupi dupo; do
  >   printf 'prelude\nimport Init.Data.Repr\ndef one : Nat := 1\n' \
  >     > "$dir/Dupa.lean"
  >   ocamlopt_lean -O3 -lean-library ../small_library -c "$dir/Dupa.lean"
  > done
  $ printf 'prelude\nimport Dupa\ndef two : Nat := one + 1\n' > dupo/Dupb.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -I dupi -c dupo/Dupb.lean \
  >   > ../include.log 2>&1
  [2]
  $ grep -o 'which is compiled in both dupo and dupi' ../include.log
  which is compiled in both dupo and dupi

A directory given by OCAMLPARAM is searched as one given by -I is.

  $ OCAMLPARAM=I=dupi,_ ocamlopt_lean -O3 -lean-library ../small_library \
  >   -c dupo/Dupb.lean > ../param.log 2>&1
  [2]
  $ grep -o 'which is compiled in both dupo and dupi' ../param.log
  which is compiled in both dupo and dupi
