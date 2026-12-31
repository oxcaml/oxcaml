The driver adds an entry point for the main of the last unit of a
program only. When that unit is compiled from Lean, the driver warns about
the main of an earlier Lean module, which nothing runs. It does not warn
when the last unit is OxCaml code, which may call that main itself.

  $ cat > Mainfirst.lean <<END
  > def main : IO UInt32 := do
  >   IO.println "main of the first"
  >   return 5
  > END
  $ echo 'def helper (n : Nat) : Nat := n + 1' > Mainless.lean
  $ ocamlopt_lean -O3 -I _lean -c Mainfirst.lean Mainless.lean
  $ ocamlopt_lean -O3 -I _lean Mainfirst.cmx Mainless.cmx -o mainfirst.exe \
  >   > link.log 2>&1
  $ grep -o 'does not run main of the Lean module of unit Mainfirst' link.log
  does not run main of the Lean module of unit Mainfirst
  $ ./mainfirst.exe
  $ ocamlopt_lean -O3 -I _lean Mainless.cmx Mainfirst.cmx -o mainlast.exe
  $ ./mainlast.exe
  main of the first
  [5]
  $ echo 'let () = print_endline "OxCaml code"' > mainhost.ml
  $ ocamlopt_lean -O3 -I _lean Mainfirst.cmx mainhost.ml -o mainhost.exe
  $ ./mainhost.exe
  OxCaml code
