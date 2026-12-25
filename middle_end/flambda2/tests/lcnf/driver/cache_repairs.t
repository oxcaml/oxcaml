A unit of the Lean directory, or the archive of the directory, that has
lost one of its files is rebuilt, together with the units that depend on
that unit. (Two compilations of a unit do not produce the same files, so
the units compiled against the first ones cannot be linked with the
second.) The check uses a Lean directory of its own, in which the unit was
first compiled after another unit by the same command. An error that can
be detected before anything is written leaves the earlier build of a
module unchanged.

  $ mkdir repairs
  $ cd repairs
  $ cat > Repair.lean <<END
  > prelude
  > import Init.Data.Repr
  > def repaired (n : Nat) : String := (repr n).pretty
  > END
  $ cat > client.ml <<END
  > let () =
  >   Lean_program.start ();
  >   print_endline (Repair.repaired (Lean_types.Nat.of_int 7))
  > END
  $ ocamlopt_lean -O3 -c Repair.lean
  $ rm _lean/lean_lib.a _lean/Init__Core.o
  $ ocamlopt_lean -O3 -c Repair.lean
  $ ls _lean/lean_lib.a _lean/Init__Core.o
  _lean/Init__Core.o
  _lean/lean_lib.a
  $ ocamlopt_lean -O3 -c -o Other.cmx Repair.lean > rename.log 2>&1
  [2]
  $ grep -o 'must be named after its unit Repair' rename.log
  must be named after its unit Repair

The link prints warnings, since client.ml is compiled without the Lean
directory in its search path.

  $ ocamlopt_lean -O3 Repair.cmx client.ml -o repair.exe > link.log 2>&1
  $ ./repair.exe
  7
