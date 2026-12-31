A module that is imported only for the effect of its initialiser is
linked from an archive, even if Lean quotes a component of its name.

Lean runs the initialiser of the imported module when it elaborates
Plugmain, so the compilation prints plug.

  $ mkdir -p quoted/Plug
  $ echo 'initialize IO.println "plug"' > quoted/Plug/2022.lean
  $ printf '%s\n' 'import Plug.«2022»' \
  >   'def main : IO Unit := IO.println "main"' > quoted/Plugmain.lean
  $ ocamlopt_lean -O3 -I _lean -lean-root quoted -c quoted/Plug/2022.lean \
  >   quoted/Plugmain.lean > compile.log 2>&1
  $ ocamlopt_lean -O3 -I _lean -a quoted/Plug__2022.cmx -o quoted/plug.cmxa
  $ ocamlopt_lean -O3 -I _lean quoted/plug.cmxa quoted/Plugmain.cmx \
  >   -o plugmain.exe
  $ ./plugmain.exe
  plug
  main
