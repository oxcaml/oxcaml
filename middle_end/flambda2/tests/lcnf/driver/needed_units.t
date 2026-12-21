A Lean module is compiled against the .cmx files of the user's modules
that it needs, so that its unit records their versions. It is an error if
OxCaml does not find the .cmx file of such a module, or finds a file other
than the one last compiled. The units of the Lean files compiled earlier
by the same command are found without -I. A unit compiled in this way is
not linked with another version of a unit that it needs.

  $ mkdir needed
  $ cat > needed/Neededsub.lean <<END
  > structure Pair where
  >   x : Nat
  >   y : Nat
  > @[noinline] def mkPair (n : Nat) : Pair := { x := n, y := n + 1 }
  > END
  $ cat > Needsub.lean <<END
  > import Neededsub
  > def main (args : List String) : IO Unit := do
  >   let p := mkPair args.length
  >   IO.println s!"{p.x} {p.y}"
  > END
  $ ocamlopt_lean -O3 -I _lean -c needed/Neededsub.lean
  $ ocamlopt_lean -O3 -I _lean -c Needsub.lean > needsub.log 2>&1
  [2]
  $ grep -o 'Neededsub.cmx is in none of the directories' needsub.log
  Neededsub.cmx is in none of the directories
  $ ocamlopt_lean -O3 -I _lean -I needed -c Needsub.lean
  $ ocamlopt_lean -O3 -I _lean needed/Neededsub.lean Needsub.lean \
  >   -o needsub.exe
  $ ./needsub.exe a b
  2 3
  $ cp needed/Neededsub.cmx Neededsub.first.cmx
  $ cat > needed/Neededsub.lean <<END
  > structure Pair where
  >   w : String
  >   x : Nat
  >   y : Nat
  > @[noinline] def mkPair (n : Nat) : Pair := { w := "w", x := n, y := n + 1 }
  > END
  $ ocamlopt_lean -O3 -I _lean -c needed/Neededsub.lean
  $ ocamlopt_lean -O3 -I _lean needed/Neededsub.cmx Needsub.cmx -o stale.exe \
  >   > needsub.log 2>&1
  [2]
  $ grep -o "Needsub.cmx was compiled against another compilation of the \
  > Lean module" needsub.log
  Needsub.cmx was compiled against another compilation of the Lean module

The current directory is searched before the directories of -I.

  $ cp Neededsub.first.cmx Neededsub.cmx
  $ ocamlopt_lean -O3 -I _lean -I needed -c Needsub.lean > needsub.log 2>&1
  [2]
  $ grep -o 'is not the file produced by the last compilation' needsub.log
  is not the file produced by the last compilation
