A module whose unit cannot be an OxCaml unit is rejected, with a message
that names the module and the unit and explains what to do.

  $ echo 'def x : Nat := 1' > Lean_probe.lean
  $ ocamlopt_lean -O3 -I _lean -c Lean_probe.lean > reserved.log 2>&1
  [2]
  $ grep -o "unit Lean_probe, a name reserved for OxCaml's libraries" \
  >   reserved.log
  unit Lean_probe, a name reserved for OxCaml's libraries
  $ echo 'def x : Nat := 1' > _probe.lean
  $ ocamlopt_lean -O3 -I _lean -c _probe.lean > underscore.log 2>&1
  [2]
  $ grep -o 'module _probe maps to the OxCaml unit _probe; expected' \
  >   underscore.log
  module _probe maps to the OxCaml unit _probe; expected

A file whose path is not the name of a module is rejected before Lean is
run, with a message that names the component at fault.

  $ echo 'def x : Nat := 1' > hello-world.lean
  $ ocamlopt_lean -O3 -I _lean -c hello-world.lean > hyphen.log 2>&1
  [2]
  $ grep -o 'which "hello-world" does not' hyphen.log
  which "hello-world" does not
  $ echo 'def x : Nat := 1' > Probe.Test.lean
  $ ocamlopt_lean -O3 -I _lean -c Probe.Test.lean > dot.log 2>&1
  [2]
  $ grep -o -F 'which "Probe.Test" does not' dot.log
  which "Probe.Test" does not

The files of a module named after a root of Lean's own libraries would
hide those libraries from Lean in the Lean directory. Such a module is
rejected before anything is written there.

  $ echo 'def x : Nat := 1' > Std.lean
  $ ocamlopt_lean -O3 -I _lean -c Std.lean > root.log 2>&1
  [2]
  $ grep -o 'also start with Std' root.log
  also start with Std
  $ test ! -e _lean/Std.olean
