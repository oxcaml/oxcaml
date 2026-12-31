An initialiser marked meta of a file without module runs like any other, as
in the program that Lean builds, which prints #[first, second] (the test
module Initmeta has the other forms of such initialisers). Under module, an
action marked meta is not run: Lean runs it where the module is loaded to
compile another, and the program that Lean builds from a main module under
module does not run it. That program prints #[second] too.

  $ cat > Metaplain.lean <<'END'
  > initialize history : IO.Ref (Array String) ← IO.mkRef #[]
  > meta initialize history.modify (·.push "first")
  > initialize history.modify (·.push "second")
  > def main : IO Unit := do IO.println (← history.get)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Metaplain.lean
  $ ocamlopt_lean -O3 -I _lean Metaplain.cmx -o metaplain.exe
  $ ./metaplain.exe
  #[first, second]
  $ cat > Metaunder.lean <<'END'
  > module
  > initialize history : IO.Ref (Array String) ← IO.mkRef #[]
  > meta initialize IO.println "first"
  > initialize history.modify (·.push "second")
  > public def main : IO Unit := do IO.println (← history.get)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Metaunder.lean
  $ ocamlopt_lean -O3 -I _lean Metaunder.cmx -o metaunder.exe
  $ ./metaunder.exe
  #[second]
