Under the internal option compiler.postponeCompile, Lean gives a
declaration its attributes and compiles it later, here when it compiles
main, which refers to it. It runs the initialisers in the order in which it
compiled them, and prints #second, first for the first program. It stores
which declarations it postponed, and not when it compiled them, so a module
with several initialisers is rejected if one of them was postponed. An only
initialiser has no order: Lean prints first, then main, for the second
program.

  $ cat > Postponed.lean <<'END'
  > module
  > public import Init
  > initialize history : IO.Ref (Array String) ← IO.mkRef #[]
  > set_option compiler.postponeCompile true in
  > @[noinline, init] def first : IO Unit := history.modify (·.push "first")
  > @[noinline, init] def second : IO Unit := history.modify (·.push "second")
  > public def main (args : List String) : IO Unit := do
  >   if args.length > 1 then first
  >   IO.println (← history.get)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Postponed.lean > postponed.log 2>&1
  [2]
  $ grep -o -F "the initialiser first (at line 5, column 0) and the other \
  > initialisers of the module: Lean postponed the compilation" postponed.log
  the initialiser first (at line 5, column 0) and the other initialisers of the module: Lean postponed the compilation
  $ cat > Postponedone.lean <<'END'
  > module
  > public import Init
  > set_option compiler.postponeCompile true in
  > @[noinline, init] def first : IO Unit := IO.println "first"
  > public def main (args : List String) : IO Unit := do
  >   if args.length > 1 then first
  >   IO.println "main"
  > END
  $ ocamlopt_lean -O3 -I _lean -c Postponedone.lean
  $ ocamlopt_lean -O3 -I _lean Postponedone.cmx -o postponedone.exe
  $ ./postponedone.exe
  first
  main
