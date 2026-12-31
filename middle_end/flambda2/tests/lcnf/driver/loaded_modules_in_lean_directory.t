With the Lean directory, the record of a unit names the compilation of
every user module that Lean loaded for the unit: the modules that its
module imports, directly or through other modules. Lean can inline all the
code of an imported module that is used. The export of the importer then
names that module nowhere, and the unit contains its code all the same.
Here Loadfast, Loadall and Loadmid only have functions that Lean inlines,
and Loaduse calls them: the units that the export of Loaduse gives are
Loaduse alone. After Loadfast is changed and compiled again, the
compilation of Loaduse is rejected until Loadall and Loadmid, which contain
code of the earlier Loadfast, are compiled again, and so is a link of the
units compiled before.

  $ fast () {
  >   printf '%s\n' prelude 'import Init.Data.Repr' \
  >     "@[inline] def fast (n : Nat) : Nat := n + $1" > Loadfast.lean
  > }
  $ printf '%s\n' prelude 'import Loadfast' 'import Init.Data.Repr' \
  >   '@[inline] def viaAll (n : Nat) : Nat := fast n' > Loadall.lean
  $ printf '%s\n' prelude 'import Loadall' 'import Init.Data.Repr' \
  >   '@[inline] def viaMid (n : Nat) : Nat := viaAll n' > Loadmid.lean
  $ printf '%s\n' prelude 'import Loadmid' 'import Init.Data.Repr' \
  >   'def direct (n : Nat) : Nat := fast n' \
  >   'def through (n : Nat) : Nat := viaMid n' > Loaduse.lean
  $ cat > load_client.ml <<END
  > let () =
  >   Lean_program.start ();
  >   let show n = Lean_types.Nat.to_string n in
  >   let ten = Lean_types.Nat.of_int 10 in
  >   Printf.printf "[%s, %s]\n"
  >     (show (Loaduse.direct ten))
  >     (show (Loaduse.through ten))
  > END
  $ fast 1
  $ ocamlopt_lean -O3 -I _lean -c Loadfast.lean
  $ ocamlopt_lean -O3 -I _lean -c Loadall.lean
  $ ocamlopt_lean -O3 -I _lean -c Loadmid.lean
  $ ocamlopt_lean -O3 -I _lean -c Loaduse.lean
  $ cat _lean/ORDER
  Loaduse
  $ cat _lean/Loaduse.lean-loaded
  Loadfast
  Loadall
  Loadmid
  $ for unit in Loadfast Loadall Loadmid Loaduse; do
  >   echo $unit needs \
  >     $(sed -n 's/^needs \([^ ]*\) .*/\1/p' _lean/$unit.lean-user)
  > done
  Loadfast needs
  Loadall needs Loadfast
  Loadmid needs Loadfast Loadall
  Loaduse needs Loadfast Loadall Loadmid
  $ ocamlopt_lean -O3 -I _lean Loaduse.cmx load_client.ml -o load.exe
  $ ./load.exe
  [11, 11]

Loadfast is compiled again. Loadall, Loadmid and Loaduse contain code of
its earlier compilation, so Loaduse is not linked with the new one.

  $ fast 2
  $ ocamlopt_lean -O3 -I _lean -c Loadfast.lean
  $ ocamlopt_lean -O3 -I _lean Loadfast.cmx Loaduse.cmx load_client.cmx \
  >   -o load.exe > link.log 2>&1
  [2]
  $ grep -o -F 'another compilation of the Lean module of unit Loadfast' \
  >   link.log
  another compilation of the Lean module of unit Loadfast

The compilation of Loaduse is rejected until each module between it and
Loadfast is compiled again, and each error names the module to compile.

  $ ocamlopt_lean -O3 -I _lean -c Loaduse.lean > loaduse.log 2>&1
  [2]
  $ grep -o -F 'the Lean unit Loadall was compiled against another' loaduse.log
  the Lean unit Loadall was compiled against another
  $ grep -o -F 'Compile the module of unit Loadall again' loaduse.log
  Compile the module of unit Loadall again
  $ ocamlopt_lean -O3 -I _lean -c Loadall.lean
  $ ocamlopt_lean -O3 -I _lean -c Loaduse.lean > loaduse.log 2>&1
  [2]
  $ grep -o -F 'the Lean unit Loadmid was compiled against another' loaduse.log
  the Lean unit Loadmid was compiled against another
  $ ocamlopt_lean -O3 -I _lean -c Loadmid.lean
  $ ocamlopt_lean -O3 -I _lean -c Loaduse.lean
  $ ocamlopt_lean -O3 -I _lean Loadfast.cmx Loadall.cmx Loadmid.cmx \
  >   Loaduse.cmx load_client.ml -o load.exe
  $ ./load.exe
  [12, 12]
