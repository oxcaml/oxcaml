The link examines the units of the archives that it is given. A program
whose Lean code is in an archive is linked with the libraries that Lean
code needs and with the size of fiber stacks set, as a program that has a
unit compiled from Lean among its files is. A library that the command
gives is not added again, whether it is given under its own name or as
another archive of the same units. A library that the driver adds comes
after the given libraries on which it depends. An archive of OxCaml units
does not give the library of Lean's units, although one of its units has
the name of a module of Lean's libraries. Each program prints what Lean
prints.

  $ mkdir -p inarchive/src/Models inarchive/obj
  $ cd inarchive
  $ cat > src/Models/Shape.lean <<END
  > prelude
  > import Init.Data.Repr
  > def area (w h : Nat) : Nat := w * h + 1
  > END
  $ cat > src/Models/Report.lean <<END
  > prelude
  > import Models.Shape
  > import Init.Data.Repr
  > def report : String :=
  >   Std.Format.pretty (repr [area 3 4, area 50000000000 6])
  > END
  $ cat > main.ml <<END
  > let () =
  >   Lean_program.start ();
  >   ignore (Unix.getpid () : int);
  >   print_endline Models__Report.report
  > END
  $ cat > Run.lean <<END
  > import Models.Report
  > def main : IO Unit := IO.println report
  > END
  $ ocamlopt_lean -O3 -lean-library ../small_library -lean-root src \
  >   -o obj/models__Shape.cmx -c src/Models/Shape.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -lean-root src \
  >   -o obj/models__Report.cmx -c src/Models/Report.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -I obj -c main.ml
  $ ocamlopt_lean -a obj/models__Shape.cmx obj/models__Report.cmx \
  >   -o models.cmxa
  $ LEAN_PATH=obj "${LEAN:-lean}" --run Run.lean > lean.out

The command gives none of the libraries.

  $ ocamlopt_lean -O3 -lean-library ../small_library models.cmxa main.cmx \
  >   -o none.exe

The command gives all of them, and names no Lean library.

  $ ocamlopt_lean -O3 unix.cmxa lean_runtime.cmxa \
  >   ../small_library/lean_lib.cmxa models.cmxa main.cmx -o all.exe

The command gives some of them.

  $ ocamlopt_lean -O3 -lean-library ../small_library unix.cmxa models.cmxa \
  >   main.cmx -o unix.exe
  $ ocamlopt_lean -O3 -lean-library ../small_library unix.cmxa \
  >   lean_runtime.cmxa models.cmxa main.cmx -o runtime.exe

The command gives the units of Lean's libraries in an archive of its own.

  $ cp ../small_library/lean_lib.cmxa renamed.cmxa
  $ cp ../small_library/lean_lib.a renamed.a
  $ ocamlopt_lean -O3 -lean-library ../small_library renamed.cmxa \
  >   models.cmxa main.cmx -o renamed.exe

The command gives an archive with an OxCaml unit named Std.

  $ echo 'let x = 42' > std.ml
  $ ocamlopt_lean -a std.ml -o helpers.cmxa
  $ ocamlopt_lean -O3 -lean-library ../small_library helpers.cmxa \
  >   models.cmxa main.cmx -o std.exe
  $ for name in none all unix runtime renamed std; do
  >   "./$name.exe" > "$name.out"
  >   diff lean.out "$name.out"
  >   grep -q -a Xfiber_stack_size "$name.exe" \
  >     || echo "the link of $name.exe did not set the size of fiber stacks"
  > done
  $ ocamlopt_lean -O3 -lean-library ../small_library -no-lean-task-fibers \
  >   models.cmxa main.cmx -o nofibers.exe
  $ grep -q -a Xfiber_stack_size nofibers.exe
  [1]
