A Lean unit compiled after an OxCaml file by the same command does not
refer to the C primitives that the OxCaml file declares.

  $ echo 'external stub : int -> int = "c_stub_defined_nowhere"' \
  >   > primitives.ml
  $ echo 'def main : IO Unit := IO.println "no stub"' > Afterprims.lean
  $ ocamlopt_lean -O3 -I _lean -c primitives.ml Afterprims.lean
  $ ocamlopt_lean -O3 -I _lean Afterprims.cmx -o afterprims.exe
  $ ./afterprims.exe
  no stub
