Compiling a module does not run its initialisers, as with Lean's own
compiler. The program runs them.

  $ printf '%s\n' 'initialize IO.FS.writeFile "note.txt" "initialised"' \
  >   'def main : IO Unit := IO.println "start"' > Initprobe.lean
  $ ocamlopt_lean -O3 -I _lean -c Initprobe.lean
  $ test ! -e note.txt
  $ ocamlopt_lean -O3 -I _lean Initprobe.cmx -o initprobe.exe
  $ ./initprobe.exe
  start
  $ echo "$(cat note.txt)"
  initialised
