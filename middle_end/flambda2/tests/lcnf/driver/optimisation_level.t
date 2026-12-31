A Lean file is compiled at -O3 unless the command or OCAMLPARAM gives another
level. The options that set a parameter of inlining still apply. small_sizes
has the values that two parameters have when no level is given, so the first
"different" shows that the default for a Lean file is a level. The check does
not distinguish -O3 from -O2, which give this file the same code.

  $ cat > Level.lean <<'END'
  > def poly (n : UInt64) : UInt64 :=
  >   let a := n * n + 1
  >   let b := a * n + (a ^^^ 5)
  >   let c := b * a + (n >>> 3)
  >   let d := c * b + (a ||| 9)
  >   c * d + (b ^^^ d)
  > def twicePoly (n : UInt64) : UInt64 := poly (poly n) + poly 3
  > END
  $ assembly() {
  >   name=$1; shift
  >   ocamlopt_lean -I _lean -S "$@" -c Level.lean && mv Level.s $name.s
  > }
  $ same() { if cmp -s $1.s $2.s; then echo same; else echo different; fi; }
  $ small_sizes="-flambda2-inline-small-function-size 10 \
  >   -flambda2-inline-large-function-size 10"
  $ assembly default
  $ assembly o3 -O3
  $ assembly small $small_sizes
  $ assembly o3_small -O3 $small_sizes
  $ same default o3
  same
  $ same default small
  different
  $ same small o3_small
  same

The OxCaml files of the same command keep their level. The numbers in the
names of symbols and labels depend on the files compiled before, so only the
names of the instructions and directives are compared.

  $ cat > plain.ml <<'END'
  > let a n = (n * n) + 1
  > let b n = a (a n) + (n * 3)
  > let c n = b (b n) + (n * 5)
  > let d n = c (c n) + (n * 7)
  > END
  $ plain() {
  >   name=$1; shift
  >   ocamlopt_lean -I _lean -S "$@" plain.ml &&
  >   grep -v '^[^[:space:]]' plain.s | awk '{ print $1 }' > $name.s
  > }
  $ plain alone -c
  $ plain alone_o3 -O3 -c
  $ plain after_lean -c Level.lean
  $ same after_lean alone
  same
  $ same after_lean alone_o3
  different
