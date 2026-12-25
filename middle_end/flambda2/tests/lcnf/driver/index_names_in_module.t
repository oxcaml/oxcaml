The exporter reruns some declarations under fresh names, and removes the
prefix from the names of the result (see "Fresh names" in
lean/tools/LcnfExport/Rerun.lean). A declaration of the program whose name
starts as a fresh name keeps its name. The module is one of Lean's module
system, whose declarations are rerun under their own names: the test module
Indexnames has the same for a file outside the module system.

  $ cat > Indexprefix.lean <<'END'
  > module
  > public section
  > inductive T | a | b (n : Nat) | c
  > namespace rerun
  > @[noinline] def score (x : T) : Nat := x.ctorIdx + 1
  > end rerun
  > def main : IO Unit := IO.println (rerun.score .c)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Indexprefix.lean
  $ ocamlopt_lean -O3 -I _lean Indexprefix.cmx -o indexprefix.exe
  $ ./indexprefix.exe
  3
