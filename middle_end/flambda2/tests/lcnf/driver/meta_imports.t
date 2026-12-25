A module imported with meta import is needed only to compile the importing
module. A program built from the importing module does not contain the
imported one and does not run its initialisers, as in Lean (which prints
hello). (This is not yet so when a meta def of the importing module refers
to the imported one, since the unit then needs it.)

  $ cat > Metadep.lean <<'END'
  > module
  > initialize IO.println "not runtime"
  > public def dep := 2
  > END
  $ cat > Metamain.lean <<'END'
  > module
  > meta import Metadep
  > public def main : IO Unit := IO.println "hello"
  > END
  $ ocamlopt_lean -O3 -I _lean -c Metadep.lean

Lean runs the initialiser of Metadep when it elaborates Metamain, so the
compilation prints its output.

  $ ocamlopt_lean -O3 -I _lean -c Metamain.lean > compile.log 2>&1
  $ grep -x Metadep _lean/Metamain.lean-deps
  [1]
  $ ocamlopt_lean -O3 -I _lean Metamain.cmx -o metamain.exe
  $ ./metamain.exe
  hello
