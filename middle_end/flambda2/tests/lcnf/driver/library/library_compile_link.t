With -lean-library, a module is compiled against the library. The modules
of the user that it imports are found in the directories given by -I. Its
outputs, and nothing else, are written beside its output prefix. Linking
writes only the program. The library is not written to: the check uses a
copy of small_library that cannot be written.

  $ cp -R -L small_library library
  $ chmod -R a-w library
  $ mkdir -p libuse/a/Text libuse/b libuse/bin
  $ cd libuse
  $ cat > a/Text/Greeting.lean <<END
  > prelude
  > import Init.Data.Repr
  > def square (n : Nat) : Nat := n * n + 1
  > END
  $ cat > b/Greet.lean <<END
  > prelude
  > import Text.Greeting
  > import Init.Data.Repr
  > def message : String :=
  >   Std.Format.pretty (repr [square 3, square 40000000000, 2])
  > END
  $ cat > main.ml <<END
  > let () =
  >   Lean_program.start ();
  >   print_endline Greet.message
  > END
  $ cat > Run.lean <<END
  > import Greet
  > def main : IO Unit := IO.println message
  > END
  $ ocamlopt_lean -O3 -lean-library ../library -lean-root a \
  >   -c a/Text/Greeting.lean
  $ ocamlopt_lean -O3 -lean-library ../library -I a -c b/Greet.lean
  $ ocamlopt_lean -O3 -lean-library ../library -I b -c main.ml
  $ ocamlopt_lean -O3 -lean-library ../library a/Text__Greeting.cmx \
  >   b/Greet.cmx main.cmx -o bin/greet.exe

The files below a, b and bin are the source of each module, the eight
files written when the module is compiled, and the program.

  $ find a b bin -type f | LC_ALL=C sort
  a/Text/Greeting.lean
  a/Text/Greeting.olean
  a/Text__Greeting.cmi
  a/Text__Greeting.cmx
  a/Text__Greeting.lcnf
  a/Text__Greeting.lean-deps
  a/Text__Greeting.lean-user
  a/Text__Greeting.mli
  a/Text__Greeting.o
  b/Greet.cmi
  b/Greet.cmx
  b/Greet.lcnf
  b/Greet.lean
  b/Greet.lean-deps
  b/Greet.lean-user
  b/Greet.mli
  b/Greet.o
  b/Greet.olean
  bin/greet.exe

The program prints what Lean prints.

  $ bin/greet.exe > greet.out
  $ LEAN_PATH=a:b "${LEAN:-lean}" --run Run.lean > lean.out
  $ diff lean.out greet.out
  $ chmod -R u+w ../library
