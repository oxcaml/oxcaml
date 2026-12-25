A program built from a Lean module runs the declaration that Lean calls
main, passing the command line and using the exit status if the type of
main has them. This holds even if another declaration would be named
main in OxCaml: OxCaml code refers to that other declaration by a
different name. A module that does not declare main is not a program,
even if it has a declaration that would be named main in OxCaml.

  $ cat > Entry.lean <<END
  > def Main : IO Unit := IO.println "not the entry point"
  > def main : IO Unit := IO.println "the entry point"
  > END
  $ ocamlopt_lean -O3 -I _lean -c Entry.lean
  $ ocamlopt_lean -O3 -I _lean Entry.cmx -o entry.exe
  $ ./entry.exe
  the entry point
  $ cat > entry_client.ml <<END
  > let () =
  >   Lean_program.start ();
  >   let first = Entry.main_Lean_Main Lean_value.token in
  >   let second = Entry.main Lean_value.token in
  >   match first, second with
  >   | Ok (), Ok () -> ()
  >   | (Ok () | Error _), (Ok () | Error _) -> exit 1
  > END
  $ ocamlopt_lean -O3 -I _lean Entry.cmx entry_client.ml -o entry_client.exe
  $ ./entry_client.exe
  not the entry point
  the entry point
  $ cat > Entryargs.lean <<END
  > def Main (args : List String) : IO UInt32 := do
  >   IO.println s!"not the entry point {args}"
  >   return 3
  > def main (args : List String) : IO UInt32 := do
  >   IO.println s!"the entry point {args}"
  >   return 7
  > END
  $ ocamlopt_lean -O3 -I _lean -c Entryargs.lean
  $ ocamlopt_lean -O3 -I _lean Entryargs.cmx -o entryargs.exe
  $ ./entryargs.exe a b
  the entry point [a, b]
  [7]

The module below has no main, so the program runs no declaration.

  $ echo 'def Main : IO Unit := IO.println "not the entry point"' > Entry.lean
  $ ocamlopt_lean -O3 -I _lean -c Entry.lean
  $ ocamlopt_lean -O3 -I _lean Entry.cmx -o entry.exe
  $ ./entry.exe
