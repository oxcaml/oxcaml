The constructor index of a value of a type without constructors is exported
as a match without alternatives (see ctorIndex in
lean/tools/LcnfExport/ToSexp.lean). No value has the type, and the code
compiled for the match fails. The program does not run that code.

  $ cat > Emptyindex.lean <<'END'
  > inductive Nothing where
  > unsafe def emptyIndex (x : Nothing) : Nat := getObjTagNat x + 1
  > def main (args : List String) : IO Unit := IO.println args.length
  > END
  $ ocamlopt_lean -O3 -I _lean -c Emptyindex.lean
  $ ocamlopt_lean -O3 -I _lean Emptyindex.cmx -o emptyindex.exe
  $ ./emptyindex.exe
  0
