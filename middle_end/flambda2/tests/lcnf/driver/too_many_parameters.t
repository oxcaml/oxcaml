A function with more parameters than OxCaml allows is rejected, with a
message that names the function.

  $ params= sum=0
  $ for i in $(seq 1 130); do
  >   params="$params (x$i : Nat)"
  >   sum="$sum + x$i"
  > done
  $ echo "@[noinline] def wide$params : Nat := $sum" > Wideparams.lean
  $ ocamlopt_lean -O3 -I _lean -c Wideparams.lean > compile.log 2>&1
  [2]
  $ grep -o 'declaration wide has 130 parameters; at most 126 are supported' \
  >   compile.log
  declaration wide has 130 parameters; at most 126 are supported
