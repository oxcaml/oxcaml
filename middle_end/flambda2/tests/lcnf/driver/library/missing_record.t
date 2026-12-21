A unit compiled from Lean whose record is missing is not linked as if it
were an OxCaml unit (without its libraries and its main). A unit is
recognised as compiled from Lean only by its .cmx file, which imports
Lean_from_lcnf. Files with the names of those of a Lean module do not make
an OxCaml unit into a Lean one. The first part of the check compiles with
a Lean directory, which starts as a copy of lean_seed.

  $ cp -R -L ../lean_seed _lean
  $ chmod -R u+w _lean
  $ echo 'def main : IO Unit := IO.println "recorded"' > Missrec.lean
  $ ocamlopt_lean -O3 -I _lean -c Missrec.lean
  $ rm _lean/Missrec.lean-user _lean/Missrec.lcnf _lean/Missrec.lean-deps
  $ ocamlopt_lean -O3 -I _lean Missrec.cmx -o missrec.exe > link.log 2>&1
  [2]
  $ grep -o -F 'Missrec.lean-user, the record of how it was compiled, is' \
  >   link.log
  Missrec.lean-user, the record of how it was compiled, is
  $ echo 'let () = print_endline "plain"' > Plainrec.ml
  $ : > _lean/Plainrec.lean-user
  $ : > _lean/Plainrec.lean-deps
  $ : > _lean/Plainrec.olean
  $ ocamlopt_lean -O3 -I _lean Plainrec.ml -o plainrec.exe
  $ rm _lean/Plainrec.lean-user _lean/Plainrec.lean-deps _lean/Plainrec.olean
  $ ./plainrec.exe
  plain
  $ mkdir -p libmiss/only
  $ printf 'prelude\nimport Init.Data.Repr\ndef missing : Nat := 1\n' \
  >   > libmiss/Libmiss.lean
  $ ocamlopt_lean -O3 -lean-library small_library -c libmiss/Libmiss.lean
  $ cp libmiss/Libmiss.cmx libmiss/Libmiss.o libmiss/only
  $ ocamlopt_lean -O3 -lean-library small_library libmiss/only/Libmiss.cmx \
  >   -o libmiss.exe > library_link.log 2>&1
  [2]
  $ grep -o -F 'Libmiss.lean-user, the record of how it was compiled, is' \
  >   library_link.log
  Libmiss.lean-user, the record of how it was compiled, is
  $ echo 'let () = print_endline "plain"' > libmiss/Plainlib.ml
  $ : > libmiss/Plainlib.lean-user
  $ : > libmiss/Plainlib.lean-deps
  $ cd libmiss
  $ ocamlopt_lean -O3 -lean-library ../small_library Plainlib.ml \
  >   -o plainlib.exe
  $ ./plainlib.exe
  plain
