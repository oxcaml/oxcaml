A command that imports a user module uses the last complete compilation
of that module, or fails. When a compilation of a module starts, the
driver removes the files that Lean wrote for the module. After a
compilation that fails, a module that imports the module is therefore
refused until the module is compiled again.

A macro of Cakes reads a constant of Flour when Cakes is compiled.

  $ printf '%s\n' module prelude 'public import Init.Prelude' \
  >   'public def Flour.grade : Nat := 77' > Flour.lean
  $ cat > Cakes.lean <<'END'
  > module
  > prelude
  > public import Init.Prelude
  > public import Init.Meta.Defs
  > public meta import Init.Meta.Defs
  > public meta import Init.Data.ToString.Basic
  > public meta import Flour
  > macro "gradeLit" : term =>
  >   pure (Lean.Syntax.mkNumLit (toString Flour.grade))
  > public def baked : Nat := gradeLit
  > END
  $ cat > client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   Printf.printf "%s %s\n"
  >     (Lean_types.Nat.to_string Flour.flour_grade)
  >     (Lean_types.Nat.to_string Cakes.baked)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Flour.lean Cakes.lean
  $ ocamlopt_lean -O3 -I _lean Flour.cmx Cakes.cmx client.ml -o client.exe
  $ ./client.exe
  77 77

A compilation of Flour that fails leaves no file that Lean writes for the
module, and Cakes is not compiled.

  $ cp Flour.lean Flour.saved
  $ echo 'def invalid := unknownName' >> Flour.lean
  $ ocamlopt_lean -O3 -I _lean -c Flour.lean > flour.log 2>&1
  [2]
  $ ls _lean | grep -c -e '^Flour\.olean' -e '^Flour\.ir'
  0
  [1]
  $ cp Flour.saved Flour.lean
  $ ocamlopt_lean -O3 -I _lean -c Cakes.lean > cakes.log 2>&1
  [2]
  $ grep -o "unknown module prefix 'Flour'" cakes.log
  unknown module prefix 'Flour'
  $ ocamlopt_lean -O3 -I _lean -c Flour.lean Cakes.lean
  $ ocamlopt_lean -O3 -I _lean Flour.cmx Cakes.cmx client.ml -o client.exe
  $ ./client.exe
  77 77

Lean searches the library directory of its toolchain after the Lean
directory. If the module had the name of a module of the toolchain, Lean
would find that module in place of the one whose compilation failed. No
user module has such a name (see unit_names.t).

  $ sed 's/Flour/Lake/' Flour.lean > Lake.lean
  $ ocamlopt_lean -O3 -I _lean -c Lake.lean > lake.log 2>&1
  [2]
  $ grep -o 'also start with Lake' lake.log
  also start with Lake
  $ test ! -e _lean/Lake.lean-user

The exporter does not rely on that list of names. It fails if Lean found
outside the Lean directory a module whose unit has a record there. Here a
script that runs Lean adds a directory to the end of Lean's search path,
where the library directory of a toolchain is. That directory has another
module Flour, which takes its constant from the module Grain, as a module
of a toolchain could.

  $ lean=$(command -v "${LEAN:-lean}")
  $ mkdir wrapper extra
  $ printf '%s\n' '#!/bin/sh' \
  >   "LEAN_PATH=\"\$LEAN_PATH:$PWD/extra\" exec \"$lean\" \"\$@\"" \
  >   > wrapper/lean
  $ chmod +x wrapper/lean
  $ printf '%s\n' module prelude 'public import Init.Prelude' \
  >   'public def Flour.grade : Nat := 5' > extra/Grain.lean
  $ printf '%s\n' module prelude 'public import Grain' > extra/Flour.lean
  $ "$lean" -o extra/Grain.olean extra/Grain.lean
  $ LEAN_PATH=extra "$lean" -o extra/Flour.olean extra/Flour.lean
  $ echo 'def invalid := unknownName' >> Flour.lean
  $ ocamlopt_lean -O3 -I _lean -lean "$PWD/wrapper/lean" -c Flour.lean \
  >   > flour.log 2>&1
  [2]
  $ cp Flour.saved Flour.lean
  $ ocamlopt_lean -O3 -I _lean -lean "$PWD/wrapper/lean" -c Cakes.lean \
  >   > cakes.log 2>&1
  [2]
  $ grep -o 'module Cakes imports the module Flour, which Lean found at' \
  >   cakes.log
  module Cakes imports the module Flour, which Lean found at
  $ grep -o 'and not in _lean, although _lean/Flour.lean-user shows' \
  >   cakes.log
  and not in _lean, although _lean/Flour.lean-user shows
  $ ocamlopt_lean -O3 -I _lean -lean "$PWD/wrapper/lean" -c Flour.lean \
  >   Cakes.lean
  $ ocamlopt_lean -O3 -I _lean Flour.cmx Cakes.cmx client.ml -o client.exe
  $ ./client.exe
  77 77
