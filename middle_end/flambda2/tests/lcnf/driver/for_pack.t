The units of Lean's libraries are not compiled as members of the pack of
-for-pack, so the option can be given to a command that has to compile
them. The pack is then linked with these units.

  $ mkdir forpack
  $ cat > forpack/Inpack.lean <<END
  > prelude
  > import Init.Data.Repr
  > def packed (n : Nat) : String := (repr n).pretty
  > END
  $ cat > forpack/client.ml <<END
  > let () =
  >   Lean_program.start ();
  >   print_endline (Pack.Inpack.packed (Lean_types.Nat.of_int 42))
  > END
  $ cd forpack
  $ ocamlopt_lean -O3 -for-pack Pack -c Inpack.lean
  $ ocamlopt_lean -O3 -I _lean -pack Inpack.cmx -o Pack.cmx
  $ ocamlopt_lean -O3 -I _lean unix.cmxa lean_runtime.cmxa _lean/lean_lib.cmxa \
  >   Pack.cmx client.ml -o packed.exe
  $ ./packed.exe
  42
