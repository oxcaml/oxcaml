With -lean-stub-missing-externs, a call to a primitive that the runtime
lacks compiles. Warning 223 [lean-unsupported] reports it once for each
declaration that calls the primitive: here main and the boxed version that
Lean generates for the primitive. -warn-error +223 makes the warning an
error. When run, the call fails with a message that names the function,
the place where it is used and the option. The call is a constant subterm
of main, which stays in main, so the message names main and not a closed
term.

In a module of Lean's libraries the call is not reported. The library
module of the check is one that the user did not compile, as in
missing_primitive.t.

The option does not change a call to a C function of the program. The call
is compiled as a call and is not reported, and the program runs as it does
without the option.

  $ unsupported="Lean module Stubbed: unsupported; the program fails if \
  > it reaches this code: in"
  $ reason="noSuchFunction is the primitive lean_no_such_function, which \
  > the OxCaml Lean runtime does not implement"
  $ cat > Stubbed.lean <<END
  > @[extern "lean_no_such_function"] opaque noSuchFunction : Nat → Nat
  > def main : IO Unit := IO.println (noSuchFunction 3)
  > END
  $ ocamlopt_lean -O3 -I _lean -lean-stub-missing-externs -c Stubbed.lean \
  >   > warning.log 2>&1
  $ for site in "noSuchFunction._boxed (Stubbed.lean:1)" \
  >     "main (Stubbed.lean:2)"; do
  >   grep -c -F -e "Warning 223 [lean-unsupported]: $unsupported \
  > $site: $reason" warning.log
  > done
  1
  1
  $ ocamlopt_lean -O3 -I _lean Stubbed.cmx -o stubbed.exe
  $ ./stubbed.exe > run.log 2>&1
  [2]
  $ grep -o -F "lean_no_such_function, used in main (Stubbed.lean:2), is not \
  > implemented in the OxCaml Lean runtime; it was compiled with \
  > -lean-stub-missing-externs\")" run.log
  lean_no_such_function, used in main (Stubbed.lean:2), is not implemented in the OxCaml Lean runtime; it was compiled with -lean-stub-missing-externs")
  $ ocamlopt_lean -O3 -I _lean -lean-stub-missing-externs -warn-error +223 \
  >   -c Stubbed.lean > error.log 2>&1
  [2]
  $ grep -o -F "Error (warning 223 [lean-unsupported]): $unsupported main \
  > (Stubbed.lean:2): $reason" error.log
  Error (warning 223 [lean-unsupported]): Lean module Stubbed: unsupported; the program fails if it reaches this code: in main (Stubbed.lean:2): noSuchFunction is the primitive lean_no_such_function, which the OxCaml Lean runtime does not implement
  $ cat > Stubbedlibrary.lean <<END
  > @[extern "lean_no_such_function"] opaque noSuchFunction : Nat → Nat
  > @[noinline] def callMissing (n : Nat) : Nat := noSuchFunction n
  > END
  $ cat > Usesstubbed.lean <<END
  > import Stubbedlibrary
  > def main (args : List String) : IO Unit :=
  >   IO.println (if args.isEmpty then 0 else callMissing 3)
  > END
  $ "${LEAN:-lean}" -o _lean/Stubbedlibrary.olean Stubbedlibrary.lean
  $ ocamlopt_lean -O3 -I _lean -lean-stub-missing-externs -warn-error +223 \
  >   Usesstubbed.lean -o usesstubbed.exe
  $ ./usesstubbed.exe
  0
  $ cat > Calledextern.lean <<END
  > @[extern "lcnf_test_add"] opaque add : UInt64 → UInt64 → UInt64
  > def main : IO Unit := IO.println (add 20 22)
  > END
  $ cat > calledextern_stubs.c <<END
  > #include <stdint.h>
  > uint64_t lcnf_test_add(uint64_t x, uint64_t y) { return x + y; }
  > END
  $ ocamlopt_lean -O3 -I _lean -lean-stub-missing-externs -warn-error +223 \
  >   -c Calledextern.lean calledextern_stubs.c
  $ ocamlopt_lean -O3 -I _lean Calledextern.cmx calledextern_stubs.o \
  >   -o calledextern.exe
  $ ./calledextern.exe
  42
