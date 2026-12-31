A backend flag given on the command line applies to a Lean file whatever
OCAMLPARAM sets, as do the defaults of these flags for Lean files.

  $ cat > Flagloop.lean <<'END'
  > @[noinline] def flagLoop (n a : Nat) : Nat :=
  >   match n with
  >   | 0 => a
  >   | n + 1 => flagLoop n (a + a)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Flagloop.lean
  $ cp _lean/Flagloop.lcnf .
  $ ocamlopt_lean -O3 -I _lean -S -c Flagloop.lcnf
  $ mv Flagloop.s flagloop.default.s
  $ ocamlopt_lean -O3 -I _lean -S -no-align-loops -c Flagloop.lcnf
  $ mv Flagloop.s flagloop.given.s

The comparisons that follow are made only where -no-align-loops changes the
code of Flagloop.lcnf. Elsewhere the check ends here, and prints nothing.

  $ if ! cmp -s flagloop.default.s flagloop.given.s; then
  >   OCAMLPARAM=_,align-loops=1 ocamlopt_lean -O3 -I _lean -S \
  >     -no-align-loops -c Flagloop.lcnf &&
  >   cmp Flagloop.s flagloop.given.s &&
  >   OCAMLPARAM=_,align-loops=0 ocamlopt_lean -O3 -I _lean -S \
  >     -c Flagloop.lcnf &&
  >   cmp Flagloop.s flagloop.default.s
  > fi
