A compilation whose elaboration fails leaves the record of the unit empty,
so that the files of the previous compilation are not linked as if they
had been compiled from the new source.

  $ echo 'def main : IO Unit := IO.println "first"' > Flip.lean
  $ ocamlopt_lean -O3 -I _lean -c Flip.lean
  $ echo 'def main : IO Unit := IO.println (1 +)' > Flip.lean
  $ ocamlopt_lean -O3 -I _lean -c Flip.lean > compile.log 2>&1
  [2]
  $ grep -q -F 'Flip.lean' compile.log
  $ ocamlopt_lean -O3 -I _lean Flip.cmx -o flip.exe > link.log 2>&1
  [2]
  $ grep -o 'started to compile the Lean module of unit Flip' link.log
  started to compile the Lean module of unit Flip
