Several Lean modules, or the LCNF files of several modules, can be
compiled by one command. With -c -o, several such inputs are rejected, as
several OxCaml files are.

  $ echo 'def squareSucc (n : Nat) : Nat := n * n + 1' > Multia.lean
  $ echo 'def cubeSucc (n : Nat) : Nat := n * n * n + 1' > Multib.lean
  $ ocamlopt_lean -O3 -I _lean -c Multia.lean Multib.lean
  $ cat > multi_client.ml <<END
  > let () =
  >   Lean_program.start ();
  >   let n = Lean_types.Nat.of_int 3 in
  >   print_endline (Lean_types.Nat.to_string (Multia.square_succ n));
  >   print_endline (Lean_types.Nat.to_string (Multib.cube_succ n))
  > END
  $ ocamlopt_lean -O3 -I _lean Multia.cmx Multib.cmx multi_client.ml \
  >   -o multi.exe
  $ ./multi.exe
  10
  28
  $ cp _lean/Multia.lcnf _lean/Multib.lcnf .

The .cmx and .o files listed below must come from the LCNF files.

  $ rm -f Multia.cmx Multia.o Multib.cmx Multib.o
  $ ocamlopt_lean -O3 -I _lean -c Multia.lcnf Multib.lcnf
  $ ls Multia.cmx Multia.o Multib.cmx Multib.o
  Multia.cmx
  Multia.o
  Multib.cmx
  Multib.o
  $ ocamlopt_lean -O3 -I _lean -c -o multi.cmx Multia.lcnf Multib.lcnf \
  >   > lcnf.log 2>&1
  [2]
  $ grep -o 'incompatible with compiling multiple files' lcnf.log
  incompatible with compiling multiple files
  $ ocamlopt_lean -O3 -I _lean -c -o multi.cmx Multia.lean Multib.lean \
  >   > lean.log 2>&1
  [2]
  $ grep -o 'incompatible with compiling multiple files' lean.log
  incompatible with compiling multiple files
