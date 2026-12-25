The checks of the driver see every file of the command, however the
command line gives it: as a bare argument, after -, which makes the next
argument a file, with -impl or -intf, or in a file of arguments of -args
or -args0.

-lean-make-library and -lean-export-library compile no file of the
command line. Such a command is rejected, with the names of its files,
before anything is written.

  $ echo 'let twice x = 2 * x' > plain.ml
  $ echo 'val twice : int -> int' > plain.mli
  $ echo 'def firstOf (x y : Nat) : Nat := x' > Picks.lean
  $ printf '%s\0' -impl plain.ml -intf plain.mli > arguments0
  $ touch refused.log before after
  $ find . | sort > before
  $ ocamlopt_lean -lean-make-library made -lean-modules Init.Prelude \
  >   - plain.ml > refused.log 2>&1
  [2]
  $ grep -o -e '-lean-make-library compiles no file given' refused.log
  -lean-make-library compiles no file given
  $ grep -o 'give the files .* in a separate command' refused.log
  give the files plain.ml in a separate command
  $ ocamlopt_lean -lean-make-library made -lean-modules Init.Prelude \
  >   -impl plain.ml > refused.log 2>&1
  [2]
  $ grep -o 'give the files .* in a separate command' refused.log
  give the files plain.ml in a separate command
  $ ocamlopt_lean -lean-make-library made -lean-modules Init.Prelude \
  >   -intf plain.mli - Picks.lean > refused.log 2>&1
  [2]
  $ grep -o 'give the files .* in a separate command' refused.log
  give the files plain.mli Picks.lean in a separate command
  $ ocamlopt_lean -lean-make-library made -lean-modules Init.Prelude \
  >   -args0 arguments0 > refused.log 2>&1
  [2]
  $ grep -o 'give the files .* in a separate command' refused.log
  give the files plain.ml plain.mli in a separate command
  $ ocamlopt_lean -lean-export-library made -lean-modules Init.Prelude \
  >   - Picks.lean > refused.log 2>&1
  [2]
  $ grep -o -e '-lean-export-library compiles no file given' refused.log
  -lean-export-library compiles no file given
  $ grep -o 'give the files .* in a separate command' refused.log
  give the files Picks.lean in a separate command

-lean-deps prints the imports of a .lean file given after -. It rejects
a file that is not a .lean file, and a .lean file that the driver
compiles as OxCaml code: one given with -impl or -intf, or an interface
according to -intf-suffix.

  $ ocamlopt_lean -lean-deps - Picks.lean
  Picks.lean: Init
  $ ocamlopt_lean -lean-deps Picks.lean -impl plain.ml > refused.log 2>&1
  [2]
  $ grep -o 'imports of .lean files only: .* is not one' refused.log
  imports of .lean files only: plain.ml is not one
  $ ocamlopt_lean -lean-deps -impl Picks.lean > refused.log 2>&1
  [2]
  $ grep -o 'imports of .lean files only: .* is given as an OxCaml file' \
  >   refused.log
  imports of .lean files only: Picks.lean is given as an OxCaml file
  $ ocamlopt_lean -lean-deps -intf-suffix .lean Picks.lean > refused.log 2>&1
  [2]
  $ grep -o 'imports of .lean files only: .* is given as an OxCaml file' \
  >   refused.log
  imports of .lean files only: Picks.lean is given as an OxCaml file
  $ find . | sort > after
  $ cmp before after
