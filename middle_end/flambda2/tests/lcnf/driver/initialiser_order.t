Lean runs the initialisers of a module in the order in which it compiled
their declarations, which it does not store. It stores the order in which
the initialisers of each attribute, init and builtin_init, were given it. A
module with initialisers of both attributes is rejected, since nothing
orders two of them with certainty: a macro can make Lean compile its
arguments in another order than that of the source (Lean prints 42 for the
first program). A module is also rejected if the positions of two
initialisers of one attribute contradict the stored order, or if Lean
declared two initialisers as one group of declarations that refer to each
other, which it compiles together.

  $ cat > Reverse.lean <<'END'
  > macro "later " a:command " after " b:command : command =>
  >   `($b:command $a:command)
  > initialize counter : IO.Ref Nat ← IO.mkRef 0
  > later builtin_initialize counter.modify (fun n => n * 2)
  >   after initialize counter.set 21
  > def main : IO Unit := do IO.println (← counter.get)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Reverse.lean > reverse.log 2>&1
  [2]
  $ grep -o -F "Lean does not record the order in which it compiled two such \
  > initialisers" reverse.log
  Lean does not record the order in which it compiled two such initialisers
  $ cat > Twokinds.lean <<'END'
  > initialize IO.println "regular"
  > builtin_initialize IO.println "builtin"
  > def main : IO Unit := IO.println "main"
  > END
  $ ocamlopt_lean -O3 -I _lean -c Twokinds.lean > twokinds.log 2>&1
  [2]
  $ grep -o -F "the initialisers initFn (at line 2, column 0) and initFn (at \
  > line 1, column 0): the first has the attribute [builtin_init]" twokinds.log
  the initialisers initFn (at line 2, column 0) and initFn (at line 1, column 0): the first has the attribute [builtin_init]
  $ cat > Lateinit.lean <<'END'
  > def first : IO Unit := IO.println "first"
  > def second : IO Unit := IO.println "second"
  > attribute [init] second
  > attribute [init] first
  > def main : IO Unit := IO.println "main"
  > END
  $ ocamlopt_lean -O3 -I _lean -c Lateinit.lean > lateinit.log 2>&1
  [2]
  $ grep -o -F "the initialisers second (at line 2, column 0) and first (at \
  > line 1, column 0): Lean gave the first its attribute before the second" \
  >   lateinit.log
  the initialisers second (at line 2, column 0) and first (at line 1, column 0): Lean gave the first its attribute before the second
  $ cat > Mutualinit.lean <<'END'
  > mutual
  > @[init] def first : IO Unit := do IO.println "first"; second
  > @[init] def second : IO Unit := IO.println "second"
  > end
  > def main : IO Unit := IO.println "main"
  > END
  $ ocamlopt_lean -O3 -I _lean -c Mutualinit.lean > mutualinit.log 2>&1
  [2]
  $ grep -o -F 'for the declarations of a mutual block' mutualinit.log
  for the declarations of a mutual block

Lean compiles the two declarations together, and runs second, then first.

  $ cat > Groupinit.lean <<'END'
  > initialize log : IO.Ref (Array String) ← IO.mkRef #[]
  > mutual
  > @[init] partial def first : IO Unit := do
  >   log.modify (·.push "first")
  >   if (← log.get).size > 100 then second
  > @[init] partial def second : IO Unit := do
  >   log.modify (·.push "second")
  >   if (← log.get).size > 100 then first
  > end
  > def main : IO Unit := do IO.println (← log.get)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Groupinit.lean > groupinit.log 2>&1
  [2]
  $ grep -o -F "the initialisers first (at line 3, column 0) and second (at \
  > line 6, column 0): Lean declared the two as one group" groupinit.log
  the initialisers first (at line 3, column 0) and second (at line 6, column 0): Lean declared the two as one group
