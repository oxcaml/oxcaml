Lean calls the external function of a declaration that an attribute command
marks extern after the declaration (Lean prints -3.250000 for the first two
programs). It stored the declaration as it was before: with its code, with
another external function, or with its initialiser. That is not what it
runs, so the declaration is rejected.

  $ cat > Lateextern.lean <<'END'
  > @[noinline] opaque transform (x : Float) : Float := x
  > attribute [extern "lean_float_negate"] transform
  > def main : IO Unit := IO.println (transform 3.25)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Lateextern.lean > lateextern.log 2>&1
  [2]
  $ grep -o -F \
  >   'declaration transform: the attribute [extern] was added after' \
  >   lateextern.log
  declaration transform: the attribute [extern] was added after
  $ cat > Twoexterns.lean <<'END'
  > @[extern "fabs"] opaque transform (x : Float) : Float
  > attribute [extern "lean_float_negate"] transform
  > def main : IO Unit := IO.println (transform 3.25)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Twoexterns.lean > twoexterns.log 2>&1
  [2]
  $ grep -o -F "declaration transform: the attribute [extern] was added after \
  > the declaration, which was external already" twoexterns.log
  declaration transform: the attribute [extern] was added after the declaration, which was external already
  $ cat > Initextern.lean <<'END'
  > initialize start : Float ← pure 3.25
  > attribute [extern "lean_float_negate"] start
  > def main : IO Unit := IO.println "main"
  > END
  $ ocamlopt_lean -O3 -I _lean -c Initextern.lean > initextern.log 2>&1
  [2]
  $ grep -o -F "declaration start: the declaration has the attribute [extern] \
  > and an initialiser" initextern.log
  declaration start: the declaration has the attribute [extern] and an initialiser

Lean stored the signature of the declaration before the attribute, and
prints 5.

  $ cat > Latetagged.lean <<'END'
  > @[extern "lean_nat_add"] opaque sum : Nat → Nat → Nat
  > attribute [tagged_return] sum
  > def main : IO Unit := IO.println (sum 2 3)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Latetagged.lean > latetagged.log 2>&1
  [2]
  $ grep -o -F \
  >   'the attribute [tagged_return] was added after the declaration of sum' \
  >   latetagged.log
  the attribute [tagged_return] was added after the declaration of sum
