Common mistakes are reported before Lean is run, or with a message that
explains what to do. These are a Lean executable that does not exist, a
Lean directory whose name cannot be passed to Lean, and a link that does
not find the Lean directory. Spaces in the list of -lean-modules are
accepted.

  $ echo 'def main : IO Unit := IO.println "hello"' > Mistake.lean
  $ ocamlopt_lean -O3 -I _lean -lean no-such-lean -c Mistake.lean \
  >   > mistake.log 2>&1
  [2]
  $ grep -o 'the Lean executable no-such-lean was not found' mistake.log
  the Lean executable no-such-lean was not found
  $ ocamlopt_lean -lean no-such-lean -lean-deps Mistake.lean > mistake.log 2>&1
  [2]
  $ grep -o 'the Lean executable no-such-lean was not found' mistake.log
  the Lean executable no-such-lean was not found
  $ mkdir 'co:lon' elsewhere
  $ ocamlopt_lean -O3 -lean-dir co:lon/_lean -c Mistake.lean > mistake.log 2>&1
  [2]
  $ grep -o 'The Lean directory co:lon/_lean has a colon in its name' \
  >   mistake.log
  The Lean directory co:lon/_lean has a colon in its name
  $ ocamlopt_lean -O3 -I _lean -c Mistake.lean
  $ (cd elsewhere && ocamlopt_lean -O3 ../Mistake.cmx -o mistake.exe) \
  >   > mistake.log 2>&1
  [2]
  $ grep -o 'give -lean-dir or -lean-library to the link as well' mistake.log
  give -lean-dir or -lean-library to the link as well
  $ ocamlopt_lean -lean-make-library spaced_library \
  >   -lean-modules "Init.Prelude, Init.Coe"
