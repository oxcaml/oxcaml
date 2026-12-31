The module of Lean's libraries that implements big numbers for Lean's own
runtime is not compiled, because it reads a big number as Lean represents
it. A declaration that refers to a declaration of that module is rejected.
A function of the program that is declared with the C name of a function of
that module is a primitive that the runtime lacks. It is rejected, or with
-lean-stub-missing-externs it stops the program when it is called.

  $ refers="declaration decimal: the declaration refers to"
  $ refers="$refers Lean.Runtime.natToDecimal"
  $ cat > Castbig.lean <<'END'
  > unsafe def decimal (n : Nat) : String := Lean.Runtime.natToDecimal n
  > END
  $ ocamlopt_lean -O3 -I _lean -c Castbig.lean > castbig.log 2>&1
  [2]
  $ grep -o -F "$refers. OxCaml does not compile the module" castbig.log
  declaration decimal: the declaration refers to Lean.Runtime.natToDecimal. OxCaml does not compile the module
  $ ocamlopt_lean -O3 -I _lean -lean-allow-unsafe-casts -c Castbig.lean \
  >   > castbig2.log 2>&1
  [2]
  $ grep -o -F "$refers" castbig2.log
  declaration decimal: the declaration refers to Lean.Runtime.natToDecimal
  $ cat > Castextern.lean <<'END'
  > @[extern "lean_nat_big_add"] opaque bigAdd (a b : @& Nat) : Nat
  > def main (args : List String) : IO Unit := do
  >   let n := if args.isEmpty then 5 else 2 ^ 70
  >   IO.println "start"
  >   IO.println (bigAdd n n)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Castextern.lean > castextern.log 2>&1
  [2]
  $ grep -o -F 'is the primitive lean_nat_big_add, which the OxCaml Lean' \
  >   castextern.log
  is the primitive lean_nat_big_add, which the OxCaml Lean
  is the primitive lean_nat_big_add, which the OxCaml Lean
  $ ocamlopt_lean -O3 -I _lean -c -lean-stub-missing-externs Castextern.lean \
  >   > stubbed.log 2>&1
  $ ocamlopt_lean -O3 -I _lean Castextern.cmx -o castextern.exe
  $ ./castextern.exe 2> small.stderr
  start
  [2]
  $ grep -o -F "lean_nat_big_add, used in main" small.stderr
  lean_nat_big_add, used in main
  $ ./castextern.exe big 2> big.stderr
  start
  [2]
  $ grep -o -F "lean_nat_big_add, used in main" big.stderr
  lean_nat_big_add, used in main
