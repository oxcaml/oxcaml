With -lean-library, a command that imports a user module uses the last
complete compilation of that module in the first searched directory in
which the driver has compiled it, or fails. The driver writes the record
of a unit (.lean-user) when the compilation of its module starts, and
removes the .olean file. After a compilation that fails, Lean can find a
module of the same name in a directory that it searches later. The
exporter then fails: a directory that Lean searched before it found the
module has the record of the unit.

A tactic of Cakes reads a constant of Flour when Cakes is compiled. The
directory later has an earlier build of Flour.

  $ flags='-O3 -lean-library small_library -lean-module'
  $ mkdir first later out
  $ flour () {
  >   printf '%s\n' module prelude 'public import Init.Prelude' \
  >     "public def Flour.grade : Nat := $1" > Flour.lean
  > }
  $ cat > Cakes.lean <<'END'
  > module
  > prelude
  > public import Init.Data.Repr
  > public meta import Lean
  > public meta import Flour
  > open Lean Elab Tactic in
  > public def baked : Nat := by
  >   run_tac closeMainGoalUsing `bake fun _ _ => pure (mkNatLit Flour.grade)
  > END
  $ cat > client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   Printf.printf "%s %s\n"
  >     (Lean_types.Nat.to_string Flour.flour_grade)
  >     (Lean_types.Nat.to_string Cakes.baked)
  > END
  $ flour 5
  $ ocamlopt_lean $flags -o later/Flour.cmx -c Flour.lean
  $ flour 77
  $ ocamlopt_lean $flags -o first/Flour.cmx -c Flour.lean

The compilation of Flour into first fails. Lean then finds the module in
later, and Cakes is not compiled.

  $ echo 'def invalid := unknownName' >> Flour.lean
  $ ocamlopt_lean $flags -o first/Flour.cmx -c Flour.lean > flour.log 2>&1
  [2]
  $ ls first
  Flour.lean-user
  $ ocamlopt_lean $flags -I first -I later -o out/Cakes.cmx -c Cakes.lean \
  >   > cakes.log 2>&1
  [2]
  $ grep -o 'module Cakes imports the module Flour, which Lean found at' \
  >   cakes.log
  module Cakes imports the module Flour, which Lean found at
  $ grep -o 'later/Flour.olean and not in first, although [^ ]* shows' \
  >   cakes.log
  later/Flour.olean and not in first, although first/Flour.lean-user shows

Once Flour is compiled into first again, Cakes is compiled against it.

  $ flour 77
  $ ocamlopt_lean $flags -o first/Flour.cmx -c Flour.lean
  $ ocamlopt_lean $flags -I first -I later -o out/Cakes.cmx -c Cakes.lean
  $ ocamlopt_lean -O3 -lean-library small_library -I first -I out \
  >   first/Flour.cmx out/Cakes.cmx client.ml -o client.exe
  $ ./client.exe
  77 77

Lean searches the library directory of its toolchain last. No user module
has the name of a module of the toolchain (see ../unit_names.t), and the
exporter does not rely on that. The record below is the one that a failed
compilation of a module Lake into the directory of the output would
leave.

  $ printf '%s\n' module prelude 'public import Init.Data.Repr' \
  >   'public meta import Lake' 'public def plain : Nat := 1' > Tins.lean
  $ : > out/Lake.lean-user
  $ ocamlopt_lean $flags -o out/Tins.cmx -c Tins.lean > tins.log 2>&1
  [2]
  $ grep -o 'and not in out, although out/Lake.lean-user shows' tins.log
  and not in out, although out/Lake.lean-user shows
  $ mv out/Lake.lean-user out/lake.lean-user
  $ ocamlopt_lean $flags -o out/Tins.cmx -c Tins.lean > tins.log 2>&1
  [2]
  $ grep -o 'and not in out, although out/lake.lean-user shows' tins.log
  and not in out, although out/lake.lean-user shows
  $ rm out/lake.lean-user
  $ ocamlopt_lean $flags -o out/Tins.cmx -c Tins.lean

With manifests, Lean finds the user modules through links to the files
that the manifests list. A listed .olean file that does not exist, for a
module that Lean then finds in the toolchain, is the same case.

  $ export MANIFEST_FILES_ROOT=.
  $ for file in Lake.olean Lake.lean-deps Lake.lcnf Lake.cmi Lake.cmx; do
  >   echo "f $file absent/$file"
  > done > lake.manifest
  $ ocamlopt_lean -nocwd $flags -I-manifest lake.manifest -o out/Tins.cmx \
  >   -c Tins.lean > listed.log 2>&1
  [2]
  $ grep -o 'which Lean found at [^ ]*' listed.log \
  >   | grep -c 'lib/lean/Lake.olean,$'
  1
  $ grep -o 'is a symbolic link to a file that does not exist' listed.log
  is a symbolic link to a file that does not exist
