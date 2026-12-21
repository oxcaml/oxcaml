The rerun gives the same types whatever the kind of the module: a module of
Lean's module system, with a private declaration; a module that imports it
with import all; a file outside the module system that imports both, with
a function that Lean inlines into its importer; and that importer.

  $ cat > Indexmod.lean <<'END'
  > module
  > public inductive Mixed where | none | one (n : Nat) | some
  > public def Mixed.index (m : Mixed) : Nat := m.ctorIdx
  > def hidden (x : Nat × Mixed) : Nat := x.2.ctorIdx + 10
  > public def viaHidden (m : Mixed) : Nat := hidden (0, m)
  > END
  $ cat > Indexmodall.lean <<'END'
  > module
  > import all Indexmod
  > public import Indexmod
  > public def both (m : Mixed) : Nat :=
  >   m.index + 100 * hidden (1, m) + 10000 * m.ctorIdx
  > END
  $ cat > Indexuser.lean <<'END'
  > import Indexmodall
  > @[inline] def firstIndex (x : Option Mixed) : Nat := (x.getD .some).ctorIdx
  > def userIndex (m : Mixed) : Nat := m.ctorIdx + viaHidden m
  > END
  $ cat > Indexmain.lean <<'END'
  > import Indexuser
  > @[noinline] def all (m : Mixed) : List Nat :=
  >   [m.index, viaHidden m, both m, firstIndex (some m), firstIndex none,
  >    userIndex m]
  > def main : IO Unit :=
  >   IO.println ([Mixed.none, .one 1, .some].map all)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Indexmod.lean Indexmodall.lean Indexuser.lean
  $ ocamlopt_lean -O3 -I _lean Indexmod.cmx Indexmodall.cmx Indexuser.cmx \
  >   Indexmain.lean -o indexmods.exe
  $ ./indexmods.exe
  [[0, 10, 1000, 0, 2, 10], [1, 11, 11101, 1, 2, 12], [2, 12, 21202, 2, 2, 14]]
