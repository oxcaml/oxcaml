The two initialisers that a single use of a macro declares with initialize
run in the order in which the macro declares them, as in Lean (which prints
first, second, main).

  $ cat > Bothinits.lean <<'END'
  > macro "makeBoth" : command => `(
  >     initialize IO.println "first"
  >     initialize IO.println "second")
  > makeBoth
  > def main : IO Unit := IO.println "main"
  > END
  $ ocamlopt_lean -O3 -I _lean -c Bothinits.lean
  $ ocamlopt_lean -O3 -I _lean Bothinits.cmx -o bothinits.exe
  $ ./bothinits.exe
  first
  second
  main
