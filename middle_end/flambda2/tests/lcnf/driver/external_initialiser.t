Lean runs the initialiser of a constant that also has an external function,
and calls the external function at each use: it prints mk runs, then 7. The
result of the initialiser is not what a use reads, so the declaration is
rejected.

  $ cat > Externinit.lean <<'END'
  > def mk : IO Nat := do IO.println "mk runs"; pure 42
  > @[extern c inline "lean_box(7)", init mk] opaque x : Nat
  > def main : IO Unit := IO.println x
  > END
  $ ocamlopt_lean -O3 -I _lean -c Externinit.lean > externinit.log 2>&1
  [2]
  $ grep -o -F "declaration x: the declaration has the attribute [extern] and \
  > an initialiser" externinit.log
  declaration x: the declaration has the attribute [extern] and an initialiser
  $ cat > Externlate.lean <<'END'
  > def mk : IO Nat := do IO.println "mk runs"; pure 42
  > @[extern c inline "lean_box(7)"] opaque x : Nat
  > attribute [init mk] x
  > def main : IO Unit := IO.println x
  > END
  $ ocamlopt_lean -O3 -I _lean -c Externlate.lean > externlate.log 2>&1
  [2]
  $ grep -o -F "declaration x: the declaration has the attribute [extern] and \
  > an initialiser" externlate.log
  declaration x: the declaration has the attribute [extern] and an initialiser
