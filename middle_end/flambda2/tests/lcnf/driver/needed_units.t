A Lean module is compiled against the .cmx files of the user's modules
that it needs, so that its unit records their versions. It is an error if
OxCaml does not find the .cmx file of such a module, or finds a file other
than the one last compiled. It is also an error if OxCaml finds a .cmi
file of such a module other than the one last compiled. The units of the
Lean files compiled earlier by the same command are found without -I. A
unit compiled in this way is not linked with another version of a unit
that it needs.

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
  $ cp needed/Neededsub.cmi Neededsub.first.cmi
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

The current directory is searched before the directories of -I. To name
the directory of the unit first with -I does not help there, so the message
also advises to remove the file, and names -nocwd.

  $ cp Neededsub.first.cmx Neededsub.cmx
  $ ocamlopt_lean -O3 -I _lean -I needed -c Needsub.lean > needsub.log 2>&1
  [2]
  $ grep -o 'is not the file produced by the last compilation' needsub.log
  is not the file produced by the last compilation
  $ grep -o 'again, remove Neededsub.cmx, or name' needsub.log
  again, remove Neededsub.cmx, or name
  $ grep -o 'before the directories of -I, unless -nocwd is given' \
  >   needsub.log
  before the directories of -I, unless -nocwd is given
  $ rm Neededsub.cmx

OxCaml takes the types of a unit from its .cmi file. The directory earlier
has the .cmi file of the first compilation and no .cmx file, and is named
before the directory of the unit. OxCaml would read the .cmi file of the
first compilation with the .cmx file of the second. The message names the
.cmi file and the record of the unit.

  $ mkdir earlier
  $ cp Neededsub.first.cmi earlier/Neededsub.cmi
  $ ocamlopt_lean -O3 -I _lean -I earlier -I needed -c Needsub.lean \
  >   > needsub.log 2>&1
  [2]
  $ grep -o 'earlier/Neededsub.cmi, which OxCaml finds in its search path' \
  >   needsub.log
  earlier/Neededsub.cmi, which OxCaml finds in its search path
  $ grep -o 'last compilation of that module (recorded in [^)]*)' needsub.log
  last compilation of that module (recorded in _lean/Neededsub.lean-user)
  $ grep -o 'name the directory of its Neededsub.cmi first with -I' \
  >   needsub.log
  name the directory of its Neededsub.cmi first with -I

A copy of the .cmi file of the last compilation is that file.

  $ cp needed/Neededsub.cmi earlier/Neededsub.cmi
  $ ocamlopt_lean -O3 -I _lean -I earlier -I needed -c Needsub.lean

The current directory is searched first for the .cmi file too, unless
-nocwd is given.

  $ rm -r earlier
  $ cp Neededsub.first.cmi Neededsub.cmi
  $ ocamlopt_lean -O3 -I _lean -I needed -c Needsub.lean > needsub.log 2>&1
  [2]
  $ grep -o 'Neededsub.cmi, which OxCaml finds in its search path' \
  >   needsub.log
  Neededsub.cmi, which OxCaml finds in its search path
  $ grep -o 'again, remove Neededsub.cmi, or name' needsub.log
  again, remove Neededsub.cmi, or name
  $ ocamlopt_lean -O3 -nocwd -I _lean -I needed -c Needsub.lean
