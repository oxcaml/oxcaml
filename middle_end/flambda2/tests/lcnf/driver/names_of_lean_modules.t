A program can declare a name that a module of Lean's library declares, if
it does not import that module. The exporter loads no more of Lean's
library than the program imports.

  $ cat > Ownjson.lean <<'END'
  > inductive Lean.Json where
  >   | null
  >   | num (n : Nat)
  > 
  > def Lean.Json.show : Lean.Json → String
  >   | .null => "null"
  >   | .num n => toString n
  > 
  > def main : IO Unit := IO.println (Lean.Json.num 3).show
  > END
  $ ocamlopt_lean -O3 -I _lean Ownjson.lean -o ownjson.exe
  $ ./ownjson.exe
  3
